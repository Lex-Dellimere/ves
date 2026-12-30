;;;; The record that the loops of walks read and write, as text in Ves and as a model.

(defpackage :walks-model
  (:use :cl :word-model :shared-choices)
  (:export #:*lists* #:*fields* #:*pack-count* #:*row-count* #:*column-count*
           #:find-list #:find-pack #:find-grid-row #:fill-contents #:digest-contents
           #:*spread-function* #:print-record-types #:print-digest-function
           #:print-record-filling))

(in-package :walks-model)

(defparameter *lists*
  '(("bytes" . "u8") ("small" . "i8") ("halves" . "i16") ("odd" . "u16") ("words" . "u32")
    ("whole" . "i32") ("longs" . "u64")))

(defparameter *fields*
  '(("first" . "u8") ("second" . "u32") ("third" . "i16") ("fourth" . "u64")))

(defparameter *pack-count* 12)

(defparameter *row-count* 7)

(defparameter *column-count* 6)

(defparameter *spread* 2654435761)

(defparameter *spread-function*
  (format nil "~{~a~%~}~%"
          (list "spread(at: usize, more: u32) = u64 {"
                "    wide = wrap(at, u64) +% more"
                ""
                (format nil "    (wide *% ~d) +% (7 *% wide *% wide)" *spread*)
                "}")))

(defstruct contents
  lists
  packs
  grid)

(defun find-list (contents name)
  (gethash name (contents-lists contents)))

(defun find-pack (contents place)
  (aref (contents-packs contents) place))

(defun find-grid-row (contents place)
  (aref (contents-grid contents) place))

(defun fill-list (type size)
  (coerce (loop for place below size
                collect (cut-number (+ (* place *spread*) (* 7 place place)) type))
          'vector))

(defun fill-lists (size)
  (let ((lists (make-hash-table :test #'equal)))
    (loop for (name . type) in *lists*
          do (setf (gethash name lists) (fill-list type size)))

    lists))

(defun fill-pack (place)
  (let ((pack (make-hash-table :test #'equal)))
    (loop for (name . type) in *fields*
          do (setf (gethash name pack)
                   (cut-number (+ (* place 40503) (length name)) type)))

    pack))

(defun fill-grid-row (row)
  (coerce (loop for column below *column-count*
                collect (cut-number (+ (* row 977) (* column 31)) "u16"))
          'vector))

(defun fill-contents (size)
  (make-contents
   :lists (fill-lists size)
   :packs (coerce (loop for place below *pack-count*
                        collect (fill-pack place))
                  'vector)
   :grid (coerce (loop for row below *row-count*
                       collect (fill-grid-row row))
                 'vector)))

(defun digest-contents (contents)
  "Gives what digest in Ves gives for the same record."
  (let ((total 7))
    (flet ((mix-in (number)
             (setf total (cut-number (+ (* total 31) number) "u64"))))
      (loop for (name) in *lists*
            do (loop for item across (find-list contents name)
                     do (mix-in item)))

      (loop for pack across (contents-packs contents)
            do (mix-in (loop for number being the hash-values of pack
                             sum number))))

    total))

(defun print-record-types (size pad)
  (let ((pack-lines (loop for (name . type) in *fields*
                          collect (format nil "~a: ~a" name type)))
        (pad-lines (unless (zerop pad)
                     (list (format nil "pad: [u8; ~d]" pad))))
        (list-lines (loop for (name . type) in *lists*
                          collect (format nil "~a: [~a; ~d]" name type size)))
        (rest-lines (list (format nil "packs: [Pack; ~d]" *pack-count*)
                          (format nil "grid: [[u16; ~d]; ~d]" *column-count* *row-count*))))
    (concatenate 'string
                 (print-block "type Pack: record" pack-lines)
                 (print-block "type Box: record" (append pad-lines list-lines rest-lines)))))

(defun print-list-digest (name)
  (format nil "sum = reduce(box.~a, sum, (held, item) -> (held *% 31) +% wrap(item, u64))" name))

(defun print-pack-digest ()
  (format nil "sum = reduce(box.packs, sum, (held, item) -> (held *% 31) +% ~a)"
          (format nil "~{wrap(item.~a, u64)~^ +% ~}" (mapcar #'car *fields*))))

(defun print-digest-function ()
  (print-block "digest(box: Box) = u64"
               (append (list "var sum: u64 = 7")
                       (loop for (name) in *lists*
                             collect (print-list-digest name))
                       (list (print-pack-digest) "sum"))))

(defun print-list-filling (size)
  (loop for (name . type) in *lists*
        collect (format nil "    ~a = map(0..~d, (at) -> wrap(spread(at, z), ~a)),"
                        name (1- size) type)))

(defun print-pack-filling ()
  (append (list (format nil "    packs = map(0..~d, (at) -> Pack {" (1- *pack-count*)))
          (loop for (name . type) in *fields*
                collect (format nil "        ~a = wrap((wrap(at, u64) *% 40503) +% ~d, ~a),"
                                name (length name) type))
          (list "    }),")))

(defun print-grid-filling ()
  (let ((item "wrap((wrap(at, u32) *% 977) +% (wrap(to, u32) *% 31), u16)"))
    (format nil "    grid = map(0..~d, (at) -> map(0..~d, (to) -> ~a)),"
            (1- *row-count*) (1- *column-count*) item)))

(defun print-record-filling (size pad)
  "These lines make in Ves what fill-contents makes in the model."
  (append (list "var box: Box = Box {")
          (unless (zerop pad)
            (list (format nil "    pad = map(1..~d, (_) -> wrap(z, u8))," pad)))
          (print-list-filling size)
          (print-pack-filling)
          (list (print-grid-filling) "}")))
