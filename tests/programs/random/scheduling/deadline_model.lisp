;;;; The rule behind a deadline against a core that takes the longest time for everything.
;;;; A reaction that ends later than its bound is a mistake in the rule. It needs no compiler.

(defpackage :deadline-model
  (:use :cl :ves-base :deadline-model-rule :deadline-model-core)
  (:export #:judge-in-folder #:summarize #:work-out-set))

(in-package :deadline-model)

(defparameter *turns* 30
  "How often each set runs, with other moments each time.")

(defparameter *length-of-a-turn* 150000)

(defun name-piece (piece)
  (etypecase piece
    (model-timer "timers")
    (model-line "lines")
    (model-alarm "alarms")
    (model-reader "reader")))

(defun work-out-set (seed plant)
  "The bounds of a set, the reactions that took longer and the largest share of a bound. All
bounds are NIL when one of them has no end."
  (let* ((system (draw-system seed))
         (parts (list-system-parts system))
         (bounds (mapcar (lambda (part) (find-bound system part plant)) parts))
         (largest 0)
         (wrong '()))
    (when (every #'identity bounds)
      (dotimes (turn *turns*)
        (let ((core (run-core system (+ (* seed 10) turn) *length-of-a-turn*)))
          (loop for part in parts
                for bound in bounds
                for measured = (find-worst core part)
                do (setf largest (max largest (/ (coerce measured 'double-float) bound)))
                   (when (> measured bound)
                     (push (format nil "~a ~d of ~d" (name-piece part) measured bound) wrong))))))

    (values (and (every #'identity bounds) bounds)
            (reverse wrong)
            largest)))

(defun judge-in-folder (compiler folder seed &key plant &allow-other-keys)
  "The note is the largest share of a bound."
  (declare (ignore compiler folder))

  (multiple-value-bind (bounds wrong largest) (work-out-set seed plant)
    (cond
      ((null bounds) (values :skipped "no bound" nil))
      (wrong (values :wrong
                     (format nil "~{~a~^, ~}" (subseq wrong 0 (min 3 (length wrong))))
                     largest))
      (t (values :right "" largest)))))

(defun count-kind (kind notes)
  (count kind notes :key #'car))

(defun summarize (notes)
  "The notes are conses of a verdict's kind and the largest share of its set."
  (let ((shares (sort (loop for (nil . share) in notes
                            when share
                              collect share)
                      #'<)))
    (append (list (format nil "~d sets, ~d more with no bound, ~d above their bound"
                          (length shares)
                          (count-kind :skipped notes)
                          (count-kind :wrong notes)))
            (when shares
              (list (format nil "the largest share of the bound: middle ~,2f, most ~,2f"
                            (nth (floor (length shares) 2) shares)
                            (car (last shares))))))))
