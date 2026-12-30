;;;; Random loops over parts of several lists of different starts, lengths and widths.

(defpackage :slices
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :slices-places
        :slices-steps)
  (:import-from :shared-choices #:print-block #:print-logged-call #:print-program-text)
  (:import-from :loop-steps #:list-lines #:run-statements)
  (:export #:*targets* #:write-program))

(in-package :slices)

(defparameter *targets*
  #("LinuxThumb" "LinuxX86_64" "LinuxThumb" "LinuxArm64" "LinuxThumb" "LinuxRISCV32"
    "LinuxX86_64" "LinuxRISCV64"))

(defparameter *function-count* 5)

(defparameter *calls-of-each* 3)

(defparameter *spread* 2654435761)

(defparameter *out-line*
  "var out: [u32; ~d] = map(0..~d, (at) -> wrap(at, u32) *% 77 +% wrap(z, u32))")

(defparameter *digest-line*
  "digest = reduce(0..~d, 7 as u64, (held, at) -> (held *% 31) +% (out[at] as u64))")

(defstruct sweep
  "A function of loops over the lists that it gets. One that asks for their lengths first gives the
compiler what it needs to leave checks out."
  name
  lists
  asks-for-lengths
  keeps-last
  statements)

(defstruct slice
  "The part of a whole list that a call hands over."
  first-place
  last-place)

(defstruct sweep-call
  "One slice for each list of the function."
  sweep
  slices
  first-number
  second-number)

(defun draw-lists (source)
  "One to three lists of different types."
  (let ((types (remove-duplicates (choose-some source *list-types* (choose-one-of source 1 2 2 3))
                                  :test #'string=)))
    (loop for type in types
          for word in '("first" "second" "third")
          collect (make-given-list :name word :type type))))

(defun write-sweep (source name)
  (let* ((lists (draw-lists source))
         (keeps-last (is-chosen source 0.3d0))
         (writer (make-writer :source source :lists lists :keeps-last keeps-last)))
    (make-sweep :name name
                :lists lists
                :asks-for-lengths (is-chosen source 0.6d0)
                :keeps-last keeps-last
                :statements (loop repeat (choose-one-of source 1 1 2)
                                  collect (draw-loop writer (make-scope) 0)))))

(defun list-all-statements (sweep)
  "The last counter goes into the total at the end."
  (append (sweep-statements sweep)
          (when (sweep-keeps-last sweep)
            (list (make-total-statement (widen (read-named "last") "u64") 7)))))

(defun print-length-line (sweep given)
  (if (sweep-asks-for-lengths sweep)
      (format nil "_ = length(~a) >= ~d or ret 0" (given-list-name given) *least-length*)
      (format nil "_ = length(~a)" (given-list-name given))))

(defun print-sweep (sweep)
  (print-block
   (format nil "~a(~{~a: [~a; ..~d], ~}change out: [u32; ~d], n: u32, m: u32) = u64"
           (sweep-name sweep)
           (loop for given in (sweep-lists sweep)
                 append (list (given-list-name given) (given-list-type given) *most-length*))
           *most-length*)
   (append (list "var total: u64 = n" "_ = m" "_ = out[0]")
           (loop for given in (sweep-lists sweep)
                 collect (print-length-line sweep given))
           (when (sweep-keeps-last sweep)
             (list "var last: usize = 0"))
           (list-lines (list-all-statements sweep))
           (list "total"))))

(defun draw-slice (source)
  (let* ((first-place (choose-one-of source 0 0 1 2 3 5 7))
         (length (choose-one-of source *least-length* 13 15 16 17 20 31 32 33))
         (end (min *most-length* (+ first-place length))))
    (make-slice :first-place first-place :last-place (1- end))))

(defun draw-calls (source sweeps)
  (loop for sweep in sweeps
        append (loop repeat *calls-of-each*
                     collect (make-sweep-call
                              :sweep sweep
                              :slices (loop repeat (length (sweep-lists sweep))
                                            collect (draw-slice source))
                              :first-number (choose-one-of source 0 1 3 6 100 #xFFFFFFFF)
                              :second-number (choose-one-of source 0 2 5 11 77 #x80000000)))))

(defun find-whole-name (type)
  "The list of the reactor with items of the type."
  (format nil "all_~a" type))

(defun list-types (sweeps)
  (remove-duplicates (loop for sweep in sweeps
                           append (mapcar #'given-list-type (sweep-lists sweep)))
                     :test #'string=))

(defun find-first-item (place type)
  (cut-number (ash (* (+ place 1) *spread*) -7) type))

(defun print-whole-list (type)
  (format nil "~a: [~a; ~d] = map(0..~d, (at) -> wrap(((((at as u64) +% 1) *% ~d) +% z) >> 7, ~a))"
          (find-whole-name type) type *most-length* (1- *most-length*) *spread* type))

(defun print-slice (given slice)
  (format nil "~a[~d..~d]"
          (find-whole-name (given-list-type given))
          (slice-first-place slice)
          (slice-last-place slice)))

(defun print-call (call index)
  (let ((sweep (sweep-call-sweep call)))
    (print-logged-call index
                       (format nil "~a(~{~a, ~}out, wrap(z, u32) +% ~d, wrap(z, u32) +% ~d)"
                               (sweep-name sweep)
                               (mapcar #'print-slice (sweep-lists sweep) (sweep-call-slices call))
                               (sweep-call-first-number call)
                               (sweep-call-second-number call)))))

(defun print-text (sweeps calls)
  (print-program-text
   (mapcar #'print-sweep sweeps)
   (append (list "z: u64 = Atomic::read(zero)"
                 (format nil *out-line* *most-length* (1- *most-length*)))
           (mapcar #'print-whole-list (list-types sweeps))
           (loop for call in calls
                 for index from 0
                 append (print-call call index))
           (list (format nil *digest-line* (1- *most-length*))
                 "Log::info(\"out {digest}\")"))))

(defun cut-slice (slice type)
  (coerce (loop for place from (slice-first-place slice) to (slice-last-place slice)
                collect (find-first-item place type))
          'vector))

(defun make-state (call out)
  (let ((state (make-hash-table :test #'equal))
        (first-number (sweep-call-first-number call)))
    (loop for given in (sweep-lists (sweep-call-sweep call))
          for slice in (sweep-call-slices call)
          do (setf (gethash (given-list-name given) state)
                   (cut-slice slice (given-list-type given))))

    (setf (gethash "out" state) out)
    (setf (gethash "n" state) first-number)
    (setf (gethash "m" state) (sweep-call-second-number call))
    (setf (gethash "total" state) first-number)
    (setf (gethash "last" state) 0)

    state))

(defun work-out-call (call out)
  (let ((state (make-state call out)))
    (catch :ret
      (run-statements (list-all-statements (sweep-call-sweep call)) state)

      (read-name state "total"))))

(defun digest-list (out)
  (reduce (lambda (held item) (cut-number (+ (* held 31) item) "u64"))
          out
          :initial-value 7))

(defun list-wanted (calls)
  "The calls share the list out, so each sees what the ones before it wrote."
  (let* ((out (coerce (loop for place below *most-length*
                            collect (* place 77))
                      'vector))
         (lines (loop for call in calls
                      for index from 0
                      collect (format nil "~d ~d" index (work-out-call call out)))))
    (append lines (list (format nil "out ~d" (digest-list out))))))

(defun write-program (seed)
  "The proof level keeps a check for each place that the compiler can't prove."
  (let* ((source (make-chance (format nil "slices ~d" seed)))
         (sweeps (loop for index below *function-count*
                       collect (write-sweep source (format nil "sweep~d" index))))
         (calls (draw-calls source sweeps)))
    (make-program :text (print-text sweeps calls)
                  :wanted (list-wanted calls)
                  :proof "Flow")))
