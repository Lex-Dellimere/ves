;;;; Draws the functions of fields.lisp, whose shifts, masks and joins nearly fit one instruction.

(defpackage :fields-maker
  (:use :cl :ves-base/seeded-random :more-random :word-model :fields-nodes)
  (:import-from :numbers-model #:list-open-marks)
  (:export #:draw-function))

(in-package :fields-maker)

(defparameter *unsigned-types* '("u8" "u16" "u32" "u64"))

(defparameter *signed-types* '("i8" "i16" "i32" "i64"))

(defparameter *narrow-types* '("u8" "u16" "u32" "i8" "i16" "i32"))

(defparameter *source-types* '("u16" "u32" "u64" "i16" "i32" "i64"))

(defparameter *tests* '("<" "<=" ">" ">=" "==" "!="))

(defstruct maker
  source
  shape
  (names (make-array 16 :adjustable t :fill-pointer 0)))

(defun draw-half (source)
  (plusp (draw-below source 2)))

(defun draw-ones (source width)
  "A run of ones at a drawn place of a number of this width."
  (let* ((place (draw-below source width))
         (size (draw-range source 1 (+ (- width place) 1))))
    (ash (1- (ash 1 size)) place)))

(defun draw-constant-value (source width)
  (case (draw-below source 8)
    (0 (choose-one-of source 0 1 2 3 5 7 10 100))
    (1 (ash 1 (draw-below source width)))
    (2 (1- (ash 1 (draw-range source 1 (1+ width)))))
    (3 (draw-ones source width))
    (4 (lognot (draw-ones source width)))
    (5 (- (ash 1 (draw-below source width))))
    (6 (choose-one-of source 256 2047 2048 4095 4096 65535 65536 #xFF00FF -1 -2049))
    (t (draw-bits source width))))

(defun draw-constant (maker type)
  (let ((value (draw-constant-value (maker-source maker) (find-width type))))
    (make-number type (cut-number value type))))

(defun convert-node (node type)
  (if (string= (node-type node) type)
      node
      (make-wrap type node)))

(defun draw-leaf (maker type)
  "A name of the type most of the time, and else any name, converted."
  (let* ((source (maker-source maker))
         (names (maker-names maker))
         (same (loop for name across names
                     when (string= (node-type name) type)
                       collect name)))
    (if (and same (< (draw-below source 10) 7))
        (choose source same)
        (convert-node (choose source names) type))))

(defun draw-masked-name (maker type)
  "A u8 from a name, held below the width of the type."
  (make-operation "u8" "&" (draw-leaf maker "u8") (make-number "u8" (1- (find-width type)))))

(defun draw-distance (maker type)
  (make-number "u8" (draw-below (maker-source maker) (find-width type))))

(defun draw-amount (maker type)
  (if (plusp (draw-below (maker-source maker) 4))
      (draw-distance maker type)
      (draw-masked-name maker type)))

(defun make-shift-by (sign node distance)
  (make-operation (node-type node) sign node (make-number "u8" distance)))

(defun draw-wider-leaf (maker distance)
  "A leaf of an unsigned type with more bits than the distance."
  (let ((wider (remove-if-not (lambda (type)
                                (> (find-width type) distance))
                              *unsigned-types*)))
    (draw-leaf maker (choose (maker-source maker) wider))))

(defun choose-wider-type (left right)
  (if (> (find-width (node-type right)) (find-width (node-type left)))
      (node-type right)
      (node-type left)))

(defun draw-two-shifts (maker type)
  (let* ((source (maker-source maker))
         (width (find-width type))
         (up (draw-range source 1 width))
         (other (draw-range source 1 width))
         (down (choose-one-of source (- width up) (- width up) other))
         (left (draw-wider-leaf maker up))
         (right (draw-wider-leaf maker down))
         (wide (choose-wider-type left right))
         (one (make-shift-by "<<" left up))
         (two (make-shift-by ">>" right down))
         (sign (choose-one-of source "|" "|" "^")))
    (make-wrap type (make-operation wide sign one two))))

(defun make-low-mask (type node size)
  (let ((mask (1- (ash 1 (min size (find-width type))))))
    (make-operation type "&" node (make-number type mask))))

(defun draw-field-part (maker type place size)
  "A narrow leaf that is moved to the place of a field, at times cut to its size first."
  (let* ((source (maker-source maker))
         (narrow (remove-if-not (lambda (other)
                                  (and (< place (find-width other))
                                       (<= (find-width other) (find-width type))))
                                *unsigned-types*))
         (inside (choose source narrow))
         (field (draw-leaf maker inside)))
    (when (draw-half source)
      (setf field (make-low-mask inside field size)))

    (when (or (plusp place) (draw-half source))
      (setf field (make-shift-by "<<" field place)))

    field))

(defun draw-put-field (maker type)
  (let* ((source (maker-source maker))
         (width (find-width type))
         (place (draw-below source width))
         (size (draw-range source 1 (+ (- width place) 1)))
         (field (draw-field-part maker type place size))
         (hole (ash (1- (ash 1 size)) place))
         (open-mask (make-number type (cut-number (lognot hole) type)))
         (others (make-operation type "&" (draw-leaf maker type) open-mask)))
    (if (draw-half source)
        (make-operation type "|" others field)
        (make-operation type "|" field others))))

(defun draw-taken-field (maker type)
  (let* ((source (maker-source maker))
         (from (choose source *source-types*))
         (leaf (draw-leaf maker from))
         (moved (make-shift-by ">>" leaf (draw-below source (find-width from)))))
    (make-wrap type (make-wrap (choose source *type-names*) moved))))

(defun draw-range-end (source type)
  (let* ((power (ash 1 (draw-below source (find-width type))))
         (small (draw-below source 200))
         (base (choose-one-of source 0 power small (ash 1 31) (ash 1 32)))
         (end (+ base (choose-one-of source 0 0 -1 1 -2)))
         (is-below (and (is-signed type) (zerop (draw-below source 3)))))
    (hold-number (if is-below (- end) end) type)))

(defun draw-range-node (maker type depth)
  (let* ((source (maker-source maker))
         (one (draw-range-end source type))
         (two (draw-range-end source type))
         (low (min one two))
         (high (max one two)))
    (when (= low high)
      (setf low (find-least type))
      (setf high (find-most type)))

    (make-range type low high (draw-node maker type (1- depth)))))

(defun draw-second (maker type depth)
  (if (draw-half (maker-source maker))
      (draw-constant maker type)
      (draw-node maker type (1- depth))))

(defun draw-mixed-bitwise (maker type depth sign)
  "Two operands in a drawn order, one perhaps of a narrower type of the same sign."
  (let* ((source (maker-source maker))
         (family (if (is-signed type) *signed-types* *unsigned-types*))
         (narrower (remove-if (lambda (other)
                                (> (find-width other) (find-width type)))
                              family))
         (other (choose source narrower))
         (one (draw-node maker type (1- depth)))
         (two (draw-node maker other (1- depth))))
    (destructuring-bind (left right) (shuffle source (list one two))
      (make-operation type sign left right))))

(defun draw-bitwise (maker type depth)
  (let* ((source (maker-source maker))
         (sign (choose-one-of source "&" "|" "^")))
    (if (draw-half source)
        (make-operation type
                        sign
                        (draw-node maker type (1- depth))
                        (draw-constant maker type))
        (draw-mixed-bitwise maker type depth sign))))

(defun draw-shift (maker type depth)
  (let ((sign (choose-one-of (maker-source maker) "<<" ">>")))
    (make-operation type sign (draw-node maker type (1- depth)) (draw-amount maker type))))

(defun draw-with-second (maker type depth signs)
  (let ((sign (choose (maker-source maker) signs)))
    (make-operation type sign (draw-node maker type (1- depth)) (draw-second maker type depth))))

(defun draw-conversion (maker type depth)
  (let ((from (choose (maker-source maker) *type-names*)))
    (make-wrap type (draw-node maker from (1- depth)))))

(defun draw-narrow-node (maker depth)
  (let ((type (choose (maker-source maker) *narrow-types*)))
    (draw-node maker type (1- depth))))

(defun draw-exact (maker type depth)
  (let* ((one (draw-narrow-node maker depth))
         (two (draw-narrow-node maker depth))
         (sign (choose-one-of (maker-source maker) "+" "-" "*")))
    (make-exact type sign one two)))

(defun draw-negation (maker type depth)
  (let ((zero (make-wrap type (make-number type 0))))
    (make-operation type "-%" zero (draw-node maker type (1- depth)))))

(defun draw-divisor (maker type depth)
  "A number to divide by, which is neither 0 nor -1."
  (let ((divisor (if (and (not (is-signed type)) (draw-half (maker-source maker)))
                     (make-operation type
                                     "|"
                                     (draw-node maker type (1- depth))
                                     (make-number type 1))
                     (draw-constant maker type))))
    (if (and (eq (node-form divisor) :number) (member (find-number divisor) '(0 -1)))
        (make-number type 3)
        divisor)))

(defun draw-division (maker type depth)
  (let* ((divisor (draw-divisor maker type depth))
         (sign (choose-one-of (maker-source maker) "/" "%")))
    (make-divide type sign (draw-node maker type (1- depth)) divisor)))

(defun draw-masked-shift (maker type depth)
  (let* ((inner (draw-node maker type (1- depth)))
         (masked (make-operation type "&" inner (draw-constant maker type))))
    (make-operation type ">>" masked (draw-distance maker type))))

(defun draw-shifted-leaf (maker type)
  (let* ((source (maker-source maker))
         (distance (draw-distance maker type))
         (shift-sign (choose-one-of source "<<" ">>"))
         (shift (make-operation type shift-sign (draw-leaf maker type) distance))
         (sign (choose-one-of source "+%" "-%" "&" "|" "^")))
    (make-operation type sign (draw-leaf maker type) shift)))

(defun draw-extreme (maker type depth)
  (let ((word (choose-one-of (maker-source maker) "min" "max")))
    (make-extreme type word (draw-node maker type (1- depth)) (draw-leaf maker type))))

(defun draw-clamp (maker type)
  (let ((from (choose (maker-source maker) *type-names*)))
    (make-clamp type (draw-node maker from 1))))

(defun draw-turn (maker type)
  (let* ((by (make-operation "u8" "|" (draw-masked-name maker type) (make-number "u8" 1)))
         (value (draw-leaf maker type))
         (signs (choose-one-of (maker-source maker) '("<<" ">>") '(">>" "<<"))))
    (make-turn type value by (first signs) (second signs))))

(defun draw-form (maker type depth way)
  "The node of one of 24 ways. The last three are for types without a sign."
  (cond
    ((< way 4) (draw-shift maker type depth))
    ((< way 7) (draw-bitwise maker type depth))
    ((< way 10) (draw-with-second maker type depth '("+%" "-%" "*%")))
    ((= way 10) (draw-with-second maker type depth '("+|" "-|" "*|")))
    ((< way 13) (draw-conversion maker type depth))
    ((= way 13) (draw-exact maker type depth))
    ((= way 14) (draw-negation maker type depth))
    ((= way 15) (draw-division maker type depth))
    ((= way 16) (draw-taken-field maker type))
    ((= way 17) (draw-masked-shift maker type depth))
    ((= way 18) (draw-shifted-leaf maker type))
    ((= way 19) (draw-extreme maker type depth))
    ((= way 20) (draw-clamp maker type))
    ((is-signed type) (draw-leaf maker type))
    ((= way 21) (draw-two-shifts maker type))
    ((= way 22) (draw-put-field maker type))
    (t (draw-turn maker type))))

(defun draw-node (maker type depth)
  (let ((source (maker-source maker)))
    (cond
      ((<= depth 0) (draw-leaf maker type))
      ((and (string= (maker-shape maker) "ranges") (zerop (draw-below source 3)))
       (draw-range-node maker type depth))
      (t (draw-form maker type depth (draw-below source 24))))))

(defun draw-test (maker)
  (let* ((source (maker-source maker))
         (type (choose source *type-names*))
         (one (draw-leaf maker type))
         (two (if (plusp (draw-below source 3))
                  (draw-constant maker type)
                  (draw-leaf maker type))))
    (when (zerop (draw-below source 4))
      (setf one (make-operation type "&" one (draw-constant maker type)))
      (setf two (make-number type 0)))

    (let ((signs (if (eq (node-form two) :number)
                     (list-open-marks (find-least type) (find-most type) (find-number two))
                     *tests*)))
      (make-test (choose source signs) one two))))

(defun draw-choice (maker type)
  (let* ((source (maker-source maker))
         (join (choose-one-of source "and" "or" "or in and" "and in or"))
         (tests (loop repeat (draw-range source 1 5)
                      collect (draw-test maker)))
         (yes (draw-node maker type 1))
         (no (draw-second maker type 1)))
    (make-choose type join tests yes no)))

(defun draw-assignment (maker index)
  (let* ((source (maker-source maker))
         (type (choose source *type-names*))
         (is-choice (zerop (draw-below source 4)))
         (value (if is-choice
                    (draw-choice maker type)
                    (draw-node maker type (choose-one-of source 1 2 3))))
         (target (make-name type (format nil "t~d" index))))
    (vector-push-extend target (maker-names maker))

    (make-assignment :target target :value value)))

(defun draw-returned (source name)
  (let ((narrow (choose-one-of source "" "" "u8" "u16" "u32")))
    (make-returned :node name
                   :narrow (if (string= narrow "") nil narrow))))

(defun draw-results (maker)
  "The names that the function adds up, or the last one when none is drawn."
  (let* ((source (maker-source maker))
         (every-result (loop for name across (maker-names maker)
                             collect (draw-returned source name)))
         (kept (loop for returned in every-result
                     when (plusp (draw-below source 3))
                       collect returned)))
    (or kept (last every-result))))

(defun tidy-steps (steps results)
  "Leaves out the steps that nothing reads, until all that stay are read."
  (loop for used = (list-used-names steps results)
        for kept = (remove-if-not (lambda (assignment)
                                    (member (find-node-name (assignment-target assignment))
                                            used
                                            :test #'string=))
                                  steps)
        until (= (length kept) (length steps))
        do (setf steps kept))

  steps)

(defun draw-parameters (source count)
  (loop for index below count
        collect (make-name (choose source *type-names*) (format nil "p~d" index))))

(defun draw-function (seed shape)
  (let* ((source (make-chance seed))
         (maker (make-maker :source source :shape shape))
         (is-long (string= shape "long"))
         (parameters (draw-parameters source (if is-long (draw-range source 3 15) 3))))
    (dolist (parameter parameters)
      (vector-push-extend parameter (maker-names maker)))

    (let* ((count (if is-long (draw-range source 10 40) (draw-range source 2 7)))
           (steps (loop for index below count
                        collect (draw-assignment maker index)))
           (results (draw-results maker)))
      (make-random-function :parameters parameters
                            :steps (tidy-steps steps results)
                            :results results))))
