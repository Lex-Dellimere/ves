;;;; What stands around the drawn functions: the first records, digest and stir, and their model.

(defpackage :local-copies-helpers
  (:use :cl :word-model :routines :local-copies-places)
  (:export #:print-helpers #:work-out-digest #:stir-numbers #:fill-pack #:print-pack))

(in-package :local-copies-helpers)

(defparameter *digest-lines*
  '(("mark" "sum = (sum *% 31) +% wrap(pack.mark, u64)")
    ("list" "for item in pack.list {" "    sum = (sum *% 31) +% wrap(item, u64)" "}")
    ("pair" "sum = (sum *% 31) +% wrap(pack.pair.left, u64)"
     "sum = (sum *% 31) +% wrap(pack.pair.right, u64)")
    ("pairs" "for pair in pack.pairs {" "    sum = (sum *% 31) +% wrap(pair.left, u64)"
     "    sum = (sum *% 31) +% wrap(pair.right, u64)" "}"))
  "How digest adds each field.")

(defun print-digest (layout)
  "The function adds the numbers of a pack in their order."
  (format nil "digest(pack: Pack) = u64 {~%~a~%}~%~%"
          (indent-lines (append (list "var sum: u64 = 7")
                                (loop for field in (list-field-names layout)
                                      append (rest (assoc field *digest-lines* :test #'string=)))
                                (list "sum"))
                        1)))

(defun print-helpers (layout)
  (format nil "~astir(change pack: Pack, number: u32) = none {
    place: usize = (number & ~d) as usize
    pack.list[place] = pack.list[place] +% wrap(number, ~a)
    pack.pair.left = pack.pair.left ^ number
}

"
          (print-digest layout) (1- (layout-size layout)) (layout-item-type layout)))

(defun work-out-digest (numbers)
  "What digest gives."
  (reduce (lambda (sum number) (cut-number (+ (* 31 sum) number) "u64"))
          numbers
          :initial-value 7))

(defun stir-numbers (layout numbers number)
  "What stir leaves in a pack."
  (let ((stirred (copy-seq numbers))
        (place (+ (find-field-start layout "list") (mod number (layout-size layout))))
        (left-place (find-field-start layout "pair")))
    (setf (aref stirred place)
          (cut-number (+ (aref stirred place) number) (layout-item-type layout)))
    (setf (aref stirred left-place) (logxor (aref stirred left-place) number))

    stirred))

(defun fill-items (layout start)
  (loop for index below (layout-size layout)
        collect (cut-number (+ start (* index 2654435)) (layout-item-type layout))))

(defun fill-pair (start)
  (list (* 3 start) (cut-number (* 5 start) "u16")))

(defun fill-pack (layout start)
  "A pack as print-pack writes it, when z is 0."
  (collect-fields layout
                  (lambda (field)
                    (cond
                      ((string= field "mark") (list (cut-number start "u8")))
                      ((string= field "list") (fill-items layout start))
                      ((string= field "pair") (fill-pair start))
                      (t (loop for index below 4
                               append (fill-pair (+ start index))))))))

(defun print-pair (start)
  (format nil "Pair { left = wrap(z +% ~d, u32), right = wrap(z +% ~d, u16) }"
          (* 3 start) (* 5 start)))

(defun print-items (layout start)
  (format nil "map(0..~d, (at) -> wrap((wrap(at, u64) *% 2654435) +% z +% ~d, ~a))"
          (1- (layout-size layout)) start (layout-item-type layout)))

(defun print-field-value (layout field start)
  (cond
    ((string= field "mark") (format nil "wrap(z +% ~d, u8)" start))
    ((string= field "list") (print-items layout start))
    ((string= field "pair") (print-pair start))
    (t (format nil "[~%~{        ~a,~%~}    ]"
               (loop for index below 4
                     collect (print-pair (+ start index)))))))

(defun print-pack (layout name start)
  (append (list (format nil "var ~a: Pack = Pack {" name))
          (loop for field in (list-field-names layout)
                collect (format nil "    ~a = ~a," field (print-field-value layout field start)))
          (list "}")))
