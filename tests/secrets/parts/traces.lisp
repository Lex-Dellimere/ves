;;;; The instructions that a core runs up to a place, and going to one of them again.

(defpackage :traces
  (:use :cl :remote-core)
  (:export #:trace-until #:go-to-step))

(in-package :traces)

(defun trace-until (core end)
  "A vector of the places that the core runs through, from the present one to that before the end."
  (coerce (loop for place = (find-place core)
                until (= place end)
                collect place
                do (step-core core))
          'vector))

(defun go-to-step (core trace index)
  "Runs from the first place of the trace to the one with this index, which must come out right."
  (when (plusp index)
    (let ((place (aref trace index)))
      (run-to core place (count place trace :start 1 :end (1+ index)))))

  (unless (= (find-place core) (aref trace index))
    (error "the core left the trace before the instruction ~d" index)))
