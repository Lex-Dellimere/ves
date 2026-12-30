;;;; The board that overwrites writes to: its records in Ves, the readers of it, and their model.

(defpackage :overwrites-board
  (:use :cl :word-model)
  (:export #:*fields* #:*lists* #:*spot-count*
           #:field-name #:field-type #:field-position
           #:board-list-name #:board-list-type #:board-list-size
           #:board-one #:board-spots #:find-items #:read-field #:fill-board
           #:mark-spot #:work-out-weight #:work-out-digest
           #:print-types #:print-board-functions #:print-spot-maker #:print-board-lines))

(in-package :overwrites-board)

(defstruct field
  name
  type
  position)

(defstruct board-list
  name
  type
  size)

(defstruct board
  one
  spots
  lists)

(defparameter *spot-count* 4)

(defparameter *fields*
  (loop for (name type) in '(("first" "u8") ("second" "u8") ("third" "u16") ("fourth" "u32")
                             ("fifth" "u64"))
        for position from 0
        collect (make-field :name name :type type :position position)))

(defparameter *lists*
  (loop for (name type size) in '(("words" "u32" 8) ("bytes" "u8" 16) ("wides" "u64" 4)
                                  ("halves" "i16" 8))
        collect (make-board-list :name name :type type :size size)))

(defparameter *mark-and-weigh* "mark(change spot: Spot, value: u32) = none {
    spot.first = wrap(value, u8)
    spot.fourth = value
    spot.first = wrap(value >> 8, u8)
}

weigh(spot: Spot, words: [u32; 8], turns: u32) = u64 {
    var sum: u64 = turns

    for at in 0..(turns & 7) {
        sum = (sum *% 31) +% words[at] +% (spot.fourth ^ (sum >> 40))
    }

    (sum ^ spot.fifth) +% spot.first +% ((spot.third as u64) << 9)
}

")

(defun find-field (name)
  (find name *fields* :key #'field-name :test #'string=))

(defun read-field (spot name)
  (aref spot (field-position (find-field name))))

(defun (setf read-field) (number spot name)
  (setf (aref spot (field-position (find-field name))) number))

(defun find-items (board name)
  (gethash name (board-lists board)))

(defun (setf find-items) (items board name)
  (setf (gethash name (board-lists board)) items))

(defun fill-spot (index)
  (map 'vector
       (lambda (field)
         (cut-number (+ (* index 1000) (* (field-position field) 7)) (field-type field)))
       *fields*))

(defun fill-items (kind)
  (coerce (loop for index below (board-list-size kind)
                collect (cut-number (+ (* index 300) 5) (board-list-type kind)))
          'vector))

(defun fill-board ()
  "The board as the program declares it, when z is 0."
  (let ((spots (loop for index below *spot-count*
                     collect (fill-spot index)))
        (lists (make-hash-table :test #'equal)))
    (dolist (kind *lists*)
      (setf (gethash (board-list-name kind) lists) (fill-items kind)))

    (make-board :one (fill-spot *spot-count*)
                :spots (coerce spots 'vector)
                :lists lists)))

(defun mark-spot (spot number)
  "What mark does to a spot."
  (setf (read-field spot "fourth") number)
  (setf (read-field spot "first") (ldb (byte 8 8) number)))

(defun work-out-weight (spot words turns)
  "What weigh gives."
  (let ((total turns))
    (loop for index from 0 to (logand turns 7)
          for high-part = (logxor (read-field spot "fourth") (ash total -40))
          do (setf total (cut-number (+ (* total 31) (aref words index) high-part) "u64")))

    (cut-number (+ (logxor total (read-field spot "fifth"))
                   (read-field spot "first")
                   (ash (read-field spot "third") 9))
                "u64")))

(defun find-factor (field)
  "What digest_of multiplies a field by."
  (+ (* (field-position field) 2) 3))

(defun work-out-spot-digest (spot)
  (loop for field in *fields*
        sum (* (aref spot (field-position field)) (find-factor field))))

(defun list-digested-numbers (board)
  "The numbers that digest takes in, in its order."
  (append (map 'list #'work-out-spot-digest (board-spots board))
          (list (work-out-spot-digest (board-one board)))
          (loop for kind in *lists*
                append (coerce (find-items board (board-list-name kind)) 'list))))

(defun work-out-digest (board)
  (reduce (lambda (total number) (cut-number (+ (* total 31) number) "u64"))
          (list-digested-numbers board)
          :initial-value 7))

(defun print-types ()
  (format nil "type Spot: record {~%~{~a~%~}}~%~%type Board: record {~%~{~a~%~}}~%~%"
          (loop for field in *fields*
                collect (format nil "    ~a: ~a" (field-name field) (field-type field)))
          (append (list "    one: Spot"
                        (format nil "    spots: [Spot; ~d]" *spot-count*))
                  (loop for kind in *lists*
                        collect (format nil "    ~a: [~a; ~d]"
                                        (board-list-name kind)
                                        (board-list-type kind)
                                        (board-list-size kind))))))

(defun print-reduction (list-name item added)
  (format nil "    sum = reduce(board.~a, sum, (held, ~a) -> (held *% 31) +% ~a)"
          list-name item added))

(defun print-digest ()
  (format nil "~{~a~%~}~%"
          (append (list "digest(board: Board) = u64 {"
                        "    var sum: u64 = 7"
                        (print-reduction "spots" "spot" "digest_of(spot)")
                        "    sum = (sum *% 31) +% digest_of(board.one)")
                  (loop for kind in *lists*
                        collect (print-reduction (board-list-name kind)
                                                 "item"
                                                 "wrap(item, u64)"))
                  (list "    sum"
                        "}"))))

(defun print-spot-digest ()
  (format nil "digest_of(spot: Spot) = u64 {~%    ~{~a~^ +% ~}~%}~%~%"
          (loop for field in *fields*
                collect (format nil "(wrap(spot.~a, u64) *% ~d)"
                                (field-name field)
                                (find-factor field)))))

(defun print-board-functions ()
  (format nil "~a~a~a" *mark-and-weigh* (print-digest) (print-spot-digest)))

(defun print-spot-maker ()
  (format nil "spot_of(from: u32) = Spot -> Spot { ~{~a~^, ~} }~%~%"
          (loop for field in *fields*
                collect (format nil "~a = wrap(from +% ~d, ~a)"
                                (field-name field)
                                (* (field-position field) 7)
                                (field-type field)))))

(defun print-list-start (kind)
  (format nil "    ~a = map(0..~d, (at) -> wrap((wrap(at, u32) *% 300) +% z +% 5, ~a)),"
          (board-list-name kind)
          (1- (board-list-size kind))
          (board-list-type kind)))

(defun print-board-lines ()
  (append (list "var board: Board = Board {"
                (format nil "    one = spot_of(z +% ~d)," (* *spot-count* 1000))
                (format nil "    spots = map(0..~d, (at) -> spot_of((wrap(at, u32) *% 1000) +% z)),"
                        (1- *spot-count*)))
          (mapcar #'print-list-start *lists*)
          (list "}")))
