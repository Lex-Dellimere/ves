;;;; Every step of a run fails once in each of three ways, with the power on.

(in-package :journal-power)

(defun go-on-after-failure (exploration state known chance left)
  "Two starts that only look, then new values, and one more look."
  (if (plusp left)
      (let ((noise (draw-noise chance state)))
        (ask-one exploration state (exploration-look exploration) known
                 (lambda (events after known)
                   (declare (ignore events))
                   (go-on-after-failure exploration after known chance (1- left)))
                 :noise noise
                 :strict nil))
      (let ((commands (append (exploration-look exploration) (list-new-values exploration))))
        (ask-one exploration state commands known
                 (lambda (events after known)
                   (declare (ignore events))
                   (ask-one exploration after (exploration-look exploration) known
                            (lambda (events after known)
                              (declare (ignore events after known)))))
                 :strict nil))))

(defun make-failing (exploration state commands known step kind)
  (lambda ()
    (let ((chance (make-chance (format nil "(~D, ~D)" step kind))))
      (make-ask :state state
                :commands commands
                :failing (list step kind)
                :then (lambda (made)
                        (let ((start (check-start made)))
                          (go-on-after-failure exploration
                                               (started-after start)
                                               (judge commands (started-events start) known nil
                                                      :strict nil :fails t)
                                               chance
                                               2)))))))

(defun list-failures (count)
  "The step and the kind of each failure."
  (loop for step from 1 to count
        append (loop for kind from 1 to 3
                     collect (list step kind))))

(defun fail-everywhere (exploration state commands known)
  "Returns the count of the steps."
  (let* ((events (run-script exploration state commands known))
         (count (count-if-not #'is-tell events)))
    (setf (exploration-log-size exploration)
          (+ #x8000 (* 2 (length events) (+ (shape-unit (exploration-shape exploration)) 12))))

    (add-source exploration
                (map-lazily (lambda (failure)
                              (destructuring-bind (step kind) failure
                                (cons (list :failing step kind)
                                      (make-failing exploration state commands known step kind))))
                            (list-failures count)))
    (run-histories exploration)

    count))
