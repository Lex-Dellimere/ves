;;;; Random layouts of packets and devices, each with its declaration in Ves.

(defpackage :layouts-types
  (:use :cl :ves-base/seeded-random :more-random)
  (:export #:field-name #:field-type #:field-bit #:field-width #:field-is-big #:field-inner
           #:field-access #:layout-name #:layout-fields #:layout-size
           #:find-type-bits #:draw-layouts))

(in-package :layouts-types)

(defstruct field
  "The type is bool, a number type or the name of the inner layout. The bit counts from the start
of its own layout."
  name
  type
  bit
  width
  is-big
  inner
  (access ""))

(defstruct layout
  name
  fields
  size)

(defstruct designer
  "What the layouts of one program share while they are drawn, the oldest layout first."
  source
  is-device
  (name-count 0)
  (layouts '()))

(defun make-name (designer start)
  (format nil "~a~d" start (incf (designer-name-count designer))))

(defun find-type-bits (type)
  (if (string= type "bool")
      1
      (parse-integer type :start 1)))

(defun draw-number-type (source size)
  (format nil "~a~d" (choose source "ui") size))

(defun draw-flag (designer bit)
  (let ((is-acknowledged (and (designer-is-device designer)
                              (is-chosen (designer-source designer) 0.25d0))))
    (make-field :name (make-name designer "flag_")
                :type "bool"
                :bit bit
                :width 1
                :access (if is-acknowledged " acknowledge" ""))))

(defun draw-aligned-field (designer bit sizes)
  "A number that fills its type. In a packet its highest byte may stand first."
  (let* ((source (designer-source designer))
         (size (choose source sizes))
         (is-big (and (not (designer-is-device designer))
                      (> size 8)
                      (is-chosen source 0.5d0))))
    (make-field :name (make-name designer "field_")
                :type (draw-number-type source size)
                :bit bit
                :width size
                :is-big is-big)))

(defun draw-narrow-field (designer bit most)
  "A number of some bits of a type, or nothing when fewer than two bits are free."
  (let* ((source (designer-source designer))
         (size (choose-one-of source 8 16 32))
         (widest (min size most)))
    (when (>= widest 2)
      (let ((width (draw-range source 2 (1+ widest))))
        (make-field :name (make-name designer "bits_")
                    :type (draw-number-type source size)
                    :bit bit
                    :width width)))))

(defun step-over (field offset)
  "The field and the offset behind it. Without a field one bit stays empty."
  (values field (+ offset (if field (field-width field) 1))))

(defun draw-field (designer start offset)
  "A field or a gap at the offset in a word. Gives the field, or nothing, and the next offset."
  (let* ((source (designer-source designer))
         (free (- 32 offset))
         (roll (draw-fraction source))
         (bit (+ start offset))
         (sizes (remove-if-not (lambda (size) (and (<= size free) (zerop (mod offset size))))
                               '(8 16 32))))
    (cond
      ((< roll 0.2d0)
       (values nil (+ offset (draw-range source 1 7))))
      ((< roll 0.45d0)
       (step-over (draw-flag designer bit) offset))
      ((and (< roll 0.7d0) sizes)
       (step-over (draw-aligned-field designer bit sizes) offset))
      (t
       (let ((most (if (designer-is-device designer) free (min free (- 8 (mod offset 8))))))
         (step-over (draw-narrow-field designer bit most) offset))))))

(defun draw-word-fields (designer start)
  "The fields of one word of 32 bits, from its lowest bit up, with gaps between them."
  (let ((offset 0))
    (loop while (< offset 32)
          nconc (multiple-value-bind (field next-offset) (draw-field designer start offset)
                  (setf offset next-offset)

                  (when field
                    (list field))))))

(defun draw-part (designer word)
  "A field at the word that holds an earlier layout, or nothing."
  (let ((source (designer-source designer)))
    (when (and (designer-layouts designer) (is-chosen source 0.8d0))
      (let ((inner (choose source (designer-layouts designer))))
        (make-field :name (make-name designer "part_")
                    :type (layout-name inner)
                    :bit (* 32 word)
                    :width (* 8 (layout-size inner))
                    :inner inner)))))

(defun draw-wide-field (designer word)
  "A field of 64 bits at the word of a packet, or nothing."
  (let ((source (designer-source designer)))
    (when (and (not (designer-is-device designer)) (is-chosen source 0.4d0))
      (make-field :name (make-name designer "wide_")
                  :type "u64"
                  :bit (* 32 word)
                  :width 64
                  :is-big (is-chosen source 0.5d0)))))

(defun draw-fields (designer)
  "Words of small fields, then maybe an earlier layout and maybe a wide number."
  (let* ((word-count (draw-range (designer-source designer) 1 6))
         (small-fields (loop for word below word-count
                             nconc (draw-word-fields designer (* 32 word))))
         (part (draw-part designer word-count))
         (part-words (if part (ceiling (layout-size (field-inner part)) 4) 0))
         (wide (draw-wide-field designer (+ word-count part-words))))
    (append small-fields
            (when part (list part))
            (when wide (list wide)))))

(defun find-size (designer fields)
  "The bytes that the fields take. A device has whole words."
  (let ((size (loop for field in fields
                    maximize (ceiling (+ (field-bit field) (field-width field)) 8))))
    (if (designer-is-device designer)
        (* 4 (ceiling size 4))
        size)))

(defun fills-whole-bytes (field)
  (and (zerop (mod (field-bit field) 8))
       (or (field-inner field)
           (= (field-width field) (find-type-bits (field-type field))))))

(defun print-field-place (field)
  (cond
    ((string= (field-type field) "bool")
     (format nil "at bit ~d" (field-bit field)))
    ((fills-whole-bytes field)
     (format nil "at byte ~d" (floor (field-bit field) 8)))
    (t
     (format nil "at bit ~d width ~d" (field-bit field) (field-width field)))))

(defun print-field-line (field)
  (format nil "    ~a: ~a~a ~a~a~%"
          (field-name field)
          (field-type field)
          (if (field-is-big field) " big" "")
          (print-field-place field)
          (field-access field)))

(defun print-declaration (source layout)
  "The lines of the fields stand in a drawn order."
  (let ((lines (mapcar #'print-field-line (layout-fields layout))))
    (format nil "type ~a: layout {~%~{~a~}}~%~%"
            (layout-name layout)
            (shuffle source lines))))

(defun draw-layout (designer)
  (let ((fields (draw-fields designer)))
    (make-layout :size (find-size designer fields)
                 :name (make-name designer "Layout")
                 :fields fields)))

(defun draw-layouts (source is-device)
  "One or two layouts, the second of which may hold the first. Gives the last one, and as a second
value the declarations of all."
  (let* ((designer (make-designer :source source :is-device is-device))
         (declarations (loop repeat (choose-one-of source 1 2 2)
                             collect (let ((layout (draw-layout designer)))
                                       (setf (designer-layouts designer)
                                             (append (designer-layouts designer) (list layout)))

                                       (print-declaration source layout)))))
    (values (first (last (designer-layouts designer)))
            (format nil "~{~a~}" declarations))))
