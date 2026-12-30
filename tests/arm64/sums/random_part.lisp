;;;; The part of 60 functions of random shape with totals of four kinds.

(in-package :arm64-list-sums)

(defun write-random-function (number kinds lines lists)
  (with-output-to-string (stream)
    (format stream "mixed_~D(~%" number)

    (dolist (name lists)
      (format stream "    ~A: [~A; ROOM],~%" name (subseq name 5)))

    (format stream "    seed: u64,~%    count: Short,~%    other: Short,~%) = u64 {~%")

    (loop for kind in kinds
          for at from 0
          do (format stream "    var total_~D: ~A = wrap(seed >> ~D, ~A)~%" at kind (* at 7) kind))

    (format stream "~%")

    (dolist (line lines)
      (write-string (write-line-text line kinds "    ") stream))

    (format stream "    ~{(wrap(total_~D, u64) *% ~D)~^ +% ~}~%}~%~%" '(0 1 1 3 2 5 3 7))))

(defun add-random-run (part chance number kinds lines lists)
  (let* ((count (draw-inclusive chance 0 300))
         (other (choose chance '(0 7 33 64 299)))
         (seed (draw-bits chance 64))
         (totals (coerce (loop for kind in kinds
                               for at from 0
                               collect (narrow-value (ash seed (* at -7)) kind))
                         'vector))
         (ends (make-drawn-ends :count count :other other)))
    (add-call part (format nil "mixed_~D(~{~A~^, ~}, ~D, ~D, ~D)"
                           number lists seed count other))

    (dolist (line lines)
      (follow-line line kinds totals ends))

    (add-wanted part
                (list number count other)
                (loop for total across totals
                      for at from 0
                      sum (* (take-long total) (1+ (* 2 at)))))))

(defun add-random-function (part chance number)
  (let* ((kinds (loop repeat 4
                      collect (choose chance *kinds*)))
         (lines (append (loop repeat (draw-inclusive chance 2 5)
                              collect (draw-line chance 0))
                        (list (make-sum-line :at 0 :low 0 :end "count" :away 0))))
         (lists (loop for kind in (sort (remove-duplicates (copy-list kinds) :test #'string=)
                                        #'string<)
                      collect (format nil "list_~A" kind))))
    (add-function part (write-random-function number kinds lines lists) 1)

    (dotimes (run 8)
      (add-random-run part chance number kinds lines lists))))

(defun make-random-part ()
  (let ((part (make-part :name "random"))
        (chance (make-chance *seed*)))
    (dotimes (number 60)
      (add-random-function part chance number))

    (finish-part part)))
