;;;; Random copies of lists between aligned places and places that are not, against a model.

(defpackage :copies
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :steps)
  (:export #:*targets* #:write-program))

(in-package :copies)

(defparameter *targets*
  #("LinuxRISCV32" "LinuxRISCV64" "LinuxX86_64" "LinuxRISCV32"
    "LinuxRISCV64" "LinuxThumb" "LinuxRISCV32" "LinuxArm64"))

(defparameter *call-count* 6)

(defparameter *sizes*
  (append (loop for size from 1 to 33 collect size)
          '(36 40 47 48 63 64 65 96 100 127 128 130 200)))

(defparameter *records* '("small" "large"))

(defparameter *item-sizes* '(("u8" . 1) ("u16" . 2) ("Mark" . 3)))

(defparameter *makers*
  '((make-list-copy . 40) (make-copy-through-name . 20) (make-copy-through-call . 25)
    (make-list-clearing . 10) (make-item-setting . 25) (make-record-copy . 4)))

(defparameter *mark-type* "type Mark: record {
    one: u8
    two: u8
    three: u8
}

")

(defparameter *mark-maker* "mark_of(number: u32) = Mark {
    Mark {
        one = wrap(number, u8),
        two = wrap(number >> 3, u8),
        three = wrap(number *% 7, u8),
    }
}

")

(defstruct shape
  kind
  size)

(defstruct field
  name
  shape)

(defstruct layout
  shapes
  fields)

(defstruct writer
  source
  layout
  (name-count 0))

(defstruct place
  record
  field)

(defun find-item-size (kind)
  (cdr (assoc kind *item-sizes* :test #'string=)))

(defun choose-shape (source)
  "A list has at most 200 bytes."
  (let* ((kind (choose-one-of source "u8" "u8" "u8" "u16" "Mark"))
         (most (floor 200 (find-item-size kind))))
    (make-shape :kind kind
                :size (choose source (remove-if (lambda (size) (> size most)) *sizes*)))))

(defun choose-padded-list (source shape index part)
  (let ((pad-size (choose-one-of source 0 1 2 3 5 7))
        (list-field (make-field :name (format nil "list~d_~d" index part) :shape shape)))
    (if (zerop pad-size)
        (list list-field)
        (list (make-field :name (format nil "pad~d_~d" index part)
                          :shape (make-shape :kind "u8" :size pad-size))
              list-field))))

(defun choose-fields (source shapes)
  (loop for shape in shapes
        for index from 0
        append (loop for part below (choose-one-of source 2 2 3)
                     append (choose-padded-list source shape index part))))

(defun choose-layout (source)
  (let ((shapes (loop repeat (choose-one-of source 1 2 3)
                      collect (choose-shape source))))
    (make-layout :shapes shapes
                 :fields (choose-fields source shapes))))

(defun is-list-field (field)
  (eql 0 (search "list" (field-name field))))

(defun list-fitting-fields (layout shape)
  (remove-if-not (lambda (field)
                   (and (is-list-field field)
                        (equalp (field-shape field) shape)))
                 (layout-fields layout)))

(defun choose-place-of (writer shape)
  (let* ((source (writer-source writer))
         (field (choose source (list-fitting-fields (writer-layout writer) shape)))
         (record (choose source *records*)))
    (make-place :record record :field field)))

(defun choose-place (writer)
  (choose-place-of writer
                   (choose (writer-source writer) (layout-shapes (writer-layout writer)))))

(defun print-place (place)
  (format nil "~a.~a" (place-record place) (field-name (place-field place))))

(defun find-kind (place)
  (shape-kind (field-shape (place-field place))))

(defun find-size (place)
  (shape-size (field-shape (place-field place))))

(defun take-name (writer start)
  (format nil "~a~d" start (incf (writer-name-count writer))))

(defun find-list (state place)
  (gethash (field-name (place-field place))
           (gethash (place-record place) state)))

(defun (setf find-list) (items state place)
  (setf (gethash (field-name (place-field place))
                 (gethash (place-record place) state))
        items))

(defun make-item (kind number)
  "What wrap and mark_of give."
  (cond ((string= kind "Mark")
         (list (ldb (byte 8 0) number) (ldb (byte 8 3) number) (ldb (byte 8 0) (* number 7))))
        ((string= kind "u8") (ldb (byte 8 0) number))
        (t (ldb (byte 16 0) number))))

(defun print-item (kind number)
  (if (string= kind "Mark")
      (format nil "mark_of(~a)" number)
      (format nil "wrap(~a, ~a)" number kind)))

(defun print-turned-item (kind number)
  (print-item kind (format nil "turn +% ~d" number)))

(defun weigh-item (item)
  "What digest adds for an item."
  (if (consp item)
      (destructuring-bind (one two three) item
        (+ one (* two 3) (* three 5)))
      item))

(defun make-list-copy (writer)
  (let* ((to (choose-place writer))
         (from (choose-place-of writer (field-shape (place-field to)))))
    (make-statement
     :lines (list (format nil "~a = ~a" (print-place to) (print-place from)))
     :work (lambda (state)
             (setf (find-list state to) (copy-seq (find-list state from)))))))

(defun make-copy-through-name (writer)
  "A copy in the function, changed in one item, that goes back to another place."
  (let* ((source (writer-source writer))
         (from (choose-place writer))
         (to (choose-place-of writer (field-shape (place-field from))))
         (kind (find-kind from))
         (size (find-size from))
         (name (take-name writer "held"))
         (index (draw-below source size))
         (number (draw-below source 65536)))
    (make-statement
     :lines (list (format nil "var ~a: [~a; ~d] = ~a" name kind size (print-place from))
                  (format nil "~a[~d] = ~a" name index (print-turned-item kind number))
                  (format nil "~a = ~a" (print-place to) name))
     :work (lambda (state)
             (let ((held (copy-seq (find-list state from))))
               (setf (aref held index) (make-item kind (+ (read-name state "turn") number)))
               (setf (find-list state to) held))))))

(defun find-other-record (record)
  (if (string= record "large")
      "small"
      "large"))

(defun write-first-items (items kind turn)
  (loop for index below (min (length items) (1+ (logand turn 3)))
        do (setf (aref items index) (make-item kind (+ turn index)))))

(defun move-items (state to from)
  "What the move functions of the program do."
  (let ((given (copy-seq (find-list state from))))
    (write-first-items given (find-kind to) (read-name state "turn"))
    (setf (find-list state to) given)))

(defun make-copy-through-call (writer)
  "A call that stays one, with places that it knows nothing of."
  (let* ((to (choose-place writer))
         (shape (field-shape (place-field to)))
         (drawn (choose-place-of writer shape))
         (from (make-place :record (find-other-record (place-record to))
                           :field (place-field drawn)))
         (number (position shape (layout-shapes (writer-layout writer)) :test #'equalp)))
    (make-statement
     :lines (list (format nil "move~d(~a, ~a, turn)" number (print-place to) (print-place from)))
     :work (lambda (state) (move-items state to from)))))

(defun make-list-clearing (writer)
  (let* ((to (choose-place writer))
         (number (choose-one-of (writer-source writer) 0 0 0 77))
         (name (take-name writer "item"))
         (kind (find-kind to))
         (size (find-size to)))
    (make-statement
     :lines (list (format nil "~a = ~a" name (print-item kind (format nil "~d as u32" number)))
                  (format nil "~a = map(0..~d, (_) -> ~a)" (print-place to) (1- size) name))
     :work (lambda (state)
             (setf (find-list state to)
                   (make-array size :initial-element (make-item kind number)))))))

(defun make-item-setting (writer)
  (let* ((source (writer-source writer))
         (to (choose-place writer))
         (kind (find-kind to))
         (index (draw-below source (find-size to)))
         (number (draw-below source 65536)))
    (make-statement
     :lines (list (format nil "~a[~d] = ~a"
                          (print-place to) index (print-turned-item kind number)))
     :work (lambda (state)
             (setf (aref (find-list state to) index)
                   (make-item kind (+ (read-name state "turn") number)))))))

(defun copy-box (box)
  "A record with lists of its own that hold the same items."
  (let ((copied (make-hash-table :test #'equal)))
    (maphash (lambda (name items) (setf (gethash name copied) (copy-seq items))) box)

    copied))

(defun make-record-copy (writer)
  (destructuring-bind (to from) (choose-some (writer-source writer) *records* 2)
    (make-statement :lines (list (format nil "~a = ~a" to from))
                    :work (lambda (state)
                            (setf (gethash to state) (copy-box (gethash from state)))))))

(defun choose-step (writer)
  (funcall (choose-weighted (writer-source writer) *makers*) writer))

(defun choose-bodies (writer)
  (loop repeat *call-count*
        collect (loop repeat (choose-one-of (writer-source writer) 3 6 10)
                      collect (choose-step writer))))

(defun print-list-type (shape)
  (format nil "[~a; ~d]" (shape-kind shape) (shape-size shape)))

(defun print-field (field)
  (format nil "    ~a: ~a" (field-name field) (print-list-type (field-shape field))))

(defun print-types (fields)
  (format nil "~atype Box: record {~%~{~a~%~}}~%~%~a"
          *mark-type*
          (mapcar #'print-field fields)
          *mark-maker*))

(defun print-move (shape index)
  (let ((type (print-list-type shape)))
    (join-lines
     (list (format nil "move~d(change to: ~a, from: ~a, turn: u32) = none {" index type type)
           "    to = from"
           ""
           (format nil "    for at in 0..~d {" (1- (min (shape-size shape) 4)))
           "        when wrap(at, u32) <= (turn & 3) {"
           (format nil "            true -> to[at] = ~a"
                   (print-item (shape-kind shape) "turn +% wrap(at, u32)"))
           "            false -> none"
           "        }"
           "    }"
           "}"
           ""
           ""))))

(defun print-moves (shapes)
  (format nil "~{~a~}"
          (loop for shape in shapes
                for index from 0
                collect (print-move shape index))))

(defun print-item-weight (kind)
  (if (string= kind "Mark")
      "wrap(item.one, u64) +% (wrap(item.two, u64) *% 3) +% (wrap(item.three, u64) *% 5)"
      "wrap(item, u64)"))

(defun print-digest-loop (field)
  (list (format nil "for item in box.~a {" (field-name field))
        (format nil "    sum = (sum *% 31) +% ~a"
                (print-item-weight (shape-kind (field-shape field))))
        "}"
        ""))

(defun print-digest (fields)
  (format nil "digest(box: Box) = u64 {~%~a~%}~%~%"
          (indent-lines (append (list "var sum: u64 = 7")
                                (loop for field in fields
                                      append (print-digest-loop field))
                                (list "sum"))
                        1)))

(defun print-work (statements index)
  (format nil "work~d(change small: Box, change large: Box, turn: u32) = none {~%~a~%}~%~%"
          index
          (indent-lines (cons "_ = turn" (list-lines statements)) 1)))

(defun print-filled-field (field first-number)
  (let ((shape (field-shape field))
        (number (format nil "(wrap(at, u32) *% 13) +% ~d +% z" first-number)))
    (format nil "    ~a = map(0..~d, (at) -> ~a),"
            (field-name field)
            (1- (shape-size shape))
            (print-item (shape-kind shape) number))))

(defun find-first-number (start order)
  (+ start (* order 29)))

(defun print-filled (fields name start)
  (append (list (format nil "var ~a: Box = Box {" name))
          (loop for field in fields
                for order from 0
                collect (print-filled-field field (find-first-number start order)))
          (list "}")))

(defun fill-items (shape first-number)
  (coerce (loop for index below (shape-size shape)
                collect (make-item (shape-kind shape) (+ (* index 13) first-number)))
          'vector))

(defun fill-box (fields start)
  "A record as the program declares it, when z is 0."
  (let ((box (make-hash-table :test #'equal)))
    (loop for field in fields
          for order from 0
          do (setf (gethash (field-name field) box)
                   (fill-items (field-shape field) (find-first-number start order))))

    box))

(defun print-work-call (index)
  (list (format nil "work~d(small, large, z +% ~d)" index index)
        (format nil "one~d = digest(small)" index)
        (format nil "two~d = digest(large)" index)
        (format nil "Log::info(\"~d {one~d} {two~d}\")" index index index)))

(defun print-start (fields)
  (print-reactor (append (list "z = Atomic::read(zero)")
                         (print-filled fields "small" 1)
                         (print-filled fields "large" 500)
                         (loop for index below *call-count*
                               append (print-work-call index)))))

(defun print-program (layout bodies)
  (format nil "zero: atomic u32 = 0~%~%~a~a~a~{~a~}~a"
          (print-types (layout-fields layout))
          (print-moves (layout-shapes layout))
          (print-digest (layout-fields layout))
          (loop for statements in bodies
                for index from 0
                collect (print-work statements index))
          (print-start (layout-fields layout))))

(defun work-out-digest (fields box)
  (let ((total 7))
    (dolist (field fields)
      (loop for item across (gethash (field-name field) box)
            do (setf total (cut-number (+ (* total 31) (weigh-item item)) "u64"))))

    total))

(defun make-state (fields)
  (let ((state (make-hash-table :test #'equal)))
    (setf (gethash "small" state) (fill-box fields 1))
    (setf (gethash "large" state) (fill-box fields 500))

    state))

(defun print-digests (fields state index)
  (format nil "~d ~d ~d"
          index
          (work-out-digest fields (gethash "small" state))
          (work-out-digest fields (gethash "large" state))))

(defun list-wanted-lines (fields bodies)
  (let ((state (make-state fields)))
    (loop for statements in bodies
          for index from 0
          do (setf (gethash "turn" state) index)
             (run-statements statements state)
          collect (print-digests fields state index))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "copies ~d" seed)))
         (proof (choose-one-of source "Errors" "Errors" "Flow"))
         (layout (choose-layout source))
         (bodies (choose-bodies (make-writer :source source :layout layout))))
    (make-program :text (print-program layout bodies)
                  :wanted (list-wanted-lines (layout-fields layout) bodies)
                  :proof proof)))
