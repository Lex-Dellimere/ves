;;;; Random layouts with fields at any byte, in records that programs change, copy and fold.

(defpackage :odd-fields
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines)
  (:import-from :loop-steps #:statement #:make-statement #:list-lines #:run-statements
                #:find-grown #:choose-proof #:print-whole-program)
  (:export #:*targets* #:write-program))

(in-package :odd-fields)

(defparameter *targets*
  #("LinuxCortexM0" "LinuxRISCV32" "LinuxCortexM0" "LinuxRISCV64" "LinuxThumb" "LinuxCortexM0"
    "LinuxArm64" "LinuxX86_64"))

(defparameter *types* '("u8" "u16" "u16" "u32" "u32" "u64"))

(defparameter *holders* '("whole.first" "whole.second" "apart")
  "The values of the outer layout that a program has.")

(defstruct field
  "Count is NIL for a single number. Inner is the shape of a field that is a layout itself."
  name
  type
  count
  inner
  place)

(defstruct shape
  name
  fields
  size)

;;; Shapes

(defun find-bytes (type)
  (/ (find-width type) 8))

(defun find-size (field)
  (if (field-inner field)
      (shape-size (field-inner field))
      (* (find-bytes (field-type field)) (or (field-count field) 1))))

(defun draw-field (source index inner)
  (if (and inner (is-chosen source 0.35d0))
      (make-field :name (format nil "part~d" index) :inner inner)
      (make-field :name (format nil "field~d" index)
                  :type (choose source *types*)
                  :count (and (is-chosen source 0.5d0) (draw-inclusive source 2 4)))))

(defun draw-shape (source name inner)
  "The first field often stands at byte 0, so that the whole is lined up and what follows is not."
  (let ((place (if (is-chosen source 0.7d0) 0 (draw-inclusive source 0 3)))
        (fields '()))
    (dotimes (index (draw-inclusive source 2 5))
      (let ((field (draw-field source index inner)))
        (setf (field-place field) place)
        (push field fields)
        (incf place (+ (find-size field) (choose-one-of source 0 0 0 1 2 3)))))

    (make-shape :name name :fields (reverse fields) :size place)))

(defun print-type (field)
  (cond ((field-inner field) (shape-name (field-inner field)))
        ((field-count field) (format nil "[~a; ~d]" (field-type field) (field-count field)))
        (t (field-type field))))

(defun print-shape (shape)
  (format nil "type ~a: layout {~%~{    ~a: ~a at byte ~d~%~}}~%~%"
          (shape-name shape)
          (loop for field in (shape-fields shape)
                append (list (field-name field) (print-type field) (field-place field)))))

;;; Values. A field holds a number, a vector or the table of a layout.

(defun find-number (seed factor addend type)
  (cut-number (+ (* seed factor) addend) type))

(defun print-number (factor addend type)
  (format nil "wrap(((seed as u64) *% ~d) +% ~d, ~a)" factor addend type))

(defun draw-numbers (source count)
  (loop repeat count
        collect (cons (draw-bits source 40) (draw-bits source 40))))

(defun draw-maker (source shape)
  "A function that fills the shape from a seed: its lines, and what gives its table."
  (let ((lines '())
        (steps '()))
    (dolist (field (shape-fields shape))
      (let* ((type (field-type field))
             (numbers (draw-numbers source (or (field-count field) 1)))
             (texts (loop for (factor . addend) in (if type numbers '())
                          collect (print-number factor addend type))))
        (push (cond ((field-inner field)
                     (format nil "~a = make_~(~a~)(seed)" (field-name field)
                             (shape-name (field-inner field))))
                    ((field-count field)
                     (format nil "~a = [~{~a~^, ~}]" (field-name field) texts))
                    (t (format nil "~a = ~a" (field-name field) (first texts))))
              lines)
        (push (cons field numbers) steps)))

    (values (reverse lines) (reverse steps))))

(defstruct maker
  shape
  lines
  steps
  inner)

(defun make-shape-maker (source shape inner)
  (multiple-value-bind (lines steps) (draw-maker source shape)
    (make-maker :shape shape :lines lines :steps steps :inner inner)))

(defun print-maker (maker)
  (let ((name (shape-name (maker-shape maker))))
    (format nil "~a~a"
            (format nil "make_~(~a~)(seed: u32) = ~a {~%    _ = seed~%" name name)
            (format nil "    ~a {~%~{        ~a,~%~}    }~%}~%~%" name (maker-lines maker)))))

(defun fill-table (maker seed)
  (let ((table (make-hash-table :test #'equal)))
    (loop for (field . numbers) in (maker-steps maker)
          for made = (loop for (factor . addend) in (if (field-type field) numbers '())
                           collect (find-number seed factor addend (field-type field)))
          do (setf (gethash (field-name field) table)
                   (cond ((field-inner field) (fill-table (maker-inner maker) seed))
                         ((field-count field) (coerce made 'vector))
                         (t (first made)))))

    table))

(defun copy-held (held)
  (typecase held
    (vector (copy-seq held))
    (hash-table (let ((copied (make-hash-table :test #'equal)))
                  (maphash (lambda (name value)
                             (setf (gethash name copied) (copy-held value)))
                           held)

                  copied))
    (t held)))

;;; Folds

(defun print-fold-line (field)
  (let ((name (field-name field)))
    (cond ((field-inner field)
           (format nil "total = (total *% 31) +% fold_~(~a~)(held.~a)"
                   (shape-name (field-inner field)) name))
          ((field-count field)
           (format nil "total = (total *% 31) +% sum_~a(held.~a)" (field-type field) name))
          (t (format nil "total = (total *% 31) +% wrap(held.~a, u64)" name)))))

(defun print-fold (shape)
  (format nil "~a~a"
          (format nil "fold_~(~a~)(held: ~a) = u64 {~%" (shape-name shape) (shape-name shape))
          (format nil "    var total: u64 = 7~%~{    ~a~%~}~%    total~%}~%~%"
                  (mapcar #'print-fold-line (shape-fields shape)))))

(defun print-sum (type)
  (format nil "sum_~a(list: [~a; ..4]) = u64 {~%    ~a~%}~%~%" type type
          "reduce(list, 5 as u64, (total, item) -> (total *% 17) +% wrap(item, u64))"))

(defun fold-held (held)
  "What the fold of a layout gives, or the number that stands for a field."
  (typecase held
    (vector (let ((total 5))
              (loop for item across held
                    do (setf total (find-grown total 17 item)))

              total))
    (t held)))

(defun fold-table (shape table)
  (let ((total 7))
    (dolist (field (shape-fields shape))
      (let ((held (gethash (field-name field) table)))
        (setf total (find-grown total 31 (if (field-inner field)
                                             (fold-table (field-inner field) held)
                                             (fold-held held))))))

    total))

;;; Statements

(defun draw-path (source shape)
  "A holder and a field of it or of a layout inside it: the text, the names on the way, the field."
  (let* ((holder (choose source *holders*))
         (field (choose source (shape-fields shape)))
         (names (list holder (field-name field))))
    (when (and (field-inner field) (is-chosen source 0.7d0))
      (setf field (choose source (shape-fields (field-inner field))))
      (setf names (append names (list (field-name field)))))

    (values (format nil "~{~a~^.~}" names) names field)))

(defun find-table (state names)
  "The table that holds the last of the names."
  (let ((table (gethash (first names) state)))
    (dolist (name (butlast (rest names)) table)
      (setf table (gethash name table)))))

(defun read-path (state names)
  (gethash (first (last names)) (find-table state names)))

(defun write-path (state names value)
  (setf (gethash (first (last names)) (find-table state names)) value))

(defun draw-store (source shape)
  "Gives one number of a field, or of one item of a list, another value."
  (multiple-value-bind (text names field) (draw-path source shape)
    (if (field-inner field)
        (draw-copy source shape)
        (let* ((factor (draw-bits source 40))
               (addend (draw-bits source 40))
               (type (field-type field))
               (count (field-count field))
               (step (draw-below source 8))
               (number (print-number factor addend type)))
          (make-statement
           :lines (list (if count
                            (format nil "~a[(seed +% ~d) % ~d] = ~a" text step count number)
                            (format nil "~a = ~a" text number)))
           :work (lambda (state)
                   (let* ((seed (gethash "seed" state))
                          (value (find-number seed factor addend type)))
                     (if count
                         (setf (aref (read-path state names) (mod (+ seed step) count)) value)
                         (write-path state names value)))))))))

(defun draw-copy (source shape)
  "Copies a field, or a whole holder, from one holder to another."
  (let ((to (choose source *holders*))
        (from (choose source *holders*)))
    (cond ((string= to from)
           (draw-copy source shape))
          ((is-chosen source 0.4d0)
           (make-statement :lines (list (format nil "~a = ~a" to from))
                           :work (lambda (state)
                                   (setf (gethash to state)
                                         (copy-held (gethash from state))))))
          (t
           (let ((name (field-name (choose source (shape-fields shape)))))
             (make-statement :lines (list (format nil "~a.~a = ~a.~a" to name from name))
                             :work (lambda (state)
                                     (write-path state (list to name)
                                                 (copy-held
                                                  (read-path state (list from name)))))))))))

(defun make-log (shape holder index)
  (make-statement
   :lines (list (format nil "seen~d = fold_~(~a~)(~a)" index (shape-name shape) holder)
                (format nil "Log::info(\"~d {seen~d}\")" index index))
   :work (lambda (state)
           (push (format nil "~d ~d" index (fold-table shape (gethash holder state)))
                 (gethash "logged" state)))))

(defun draw-statements (source shape)
  "At the end every holder is logged, since the build refuses a name that nothing reads."
  (append (loop for index below (draw-inclusive source 6 16)
                collect (case (draw-below source 5)
                          ((0 1) (draw-store source shape))
                          ((2 3) (draw-copy source shape))
                          (t (make-log shape (choose source *holders*) index))))
          (loop for holder in *holders*
                for index from 100
                collect (make-log shape holder index))))

;;; Programs

(defun list-used-types (shapes)
  (remove-duplicates (loop for shape in shapes
                           append (loop for field in (shape-fields shape)
                                        when (field-count field)
                                          collect (field-type field)))
                     :test #'string=))

(defun list-start-lines (shape seed)
  (let ((name (shape-name shape)))
    (list (format nil "seed = Atomic::read(zero) +% ~d" seed)
          "var whole: Whole = Whole {"
          (format nil "    first = make_~(~a~)(seed)," name)
          (format nil "    second = make_~(~a~)(seed +% 1)," name)
          "}"
          (format nil "var apart: ~a = make_~(~a~)(seed +% 2)" name name))))

(defun start-state (maker seed)
  (let ((state (make-hash-table :test #'equal)))
    (setf (gethash "seed" state) seed)

    (loop for holder in *holders*
          for added from 0
          do (setf (gethash holder state) (fill-table maker (+ seed added))))

    state))

(defparameter *whole*
  (format nil "type Whole: record {~%    first: Outer~%    second: Outer~%}~%~%"))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "odd fields ~d" seed)))
         (inner (draw-shape source "Inner" nil))
         (outer (draw-shape source "Outer" inner))
         (inner-maker (make-shape-maker source inner nil))
         (outer-maker (make-shape-maker source outer inner-maker))
         (first-seed (draw-bits source 31))
         (statements (draw-statements source outer))
         (state (start-state outer-maker first-seed)))
    (run-statements statements state)
    (make-program
     :text (print-whole-program
            (append (list (print-shape inner) (print-shape outer) *whole*)
                    (mapcar #'print-sum (list-used-types (list inner outer)))
                    (list (print-maker inner-maker) (print-maker outer-maker)
                          (print-fold inner) (print-fold outer)))
            (append (list-start-lines outer first-seed) (list-lines statements)))
     :wanted (reverse (gethash "logged" state))
     :proof (choose-proof source))))
