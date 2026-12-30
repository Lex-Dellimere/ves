;;;; A line of a random function: a sum, a total that feeds another, a loop or a condition.

(in-package :arm64-list-sums)

(defstruct sum-line
  at
  low
  end
  away)

(defstruct carry-line
  to
  source)

(defstruct block-line
  is-rounds
  turns
  lines)

(defun draw-end (chance low)
  "count, other or a number."
  (let ((ends (list "count" "count" "other"
                    (format nil "~D" (draw-inclusive chance low 200)))))
    (choose chance ends)))

(defun draw-sum-line (chance)
  (let* ((away (choose chance '(0 0 0 -3 1 40)))
         (low (max (choose chance '(0 0 1 2 9)) (- away)))
         (end (draw-end chance low)))
    (make-sum-line :at (draw-below chance 4) :low low :end end :away away)))

(defun draw-line (chance depth)
  (let ((form (choose chance (append (make-list 5 :initial-element "sum")
                                     '("carry")
                                     (when (< depth 2)
                                       '("rounds" "when"))))))
    (cond ((string= form "sum") (draw-sum-line chance))
          ((string= form "carry")
           (let ((to (draw-below chance 4)))
             (make-carry-line :to to :source (draw-below chance 4))))
          (t
           (let ((turns (draw-inclusive chance 1 4)))
             (make-block-line :is-rounds (string= form "rounds")
                              :turns turns
                              :lines (loop repeat (draw-inclusive chance 1 3)
                                           collect (draw-line chance (1+ depth)))))))))

(defun write-index (away)
  (cond ((zerop away) "index")
        ((plusp away) (format nil "index + ~D" away))
        (t (format nil "index - ~D" (- away)))))

(defun is-named-end (end)
  (every #'alpha-char-p end))

(defun write-sum-line (line kinds space)
  (let* ((end (sum-line-end line))
         (last-index (if (is-named-end end)
                         (format nil "(~A - 1)" end)
                         (format nil "~D" (1- (parse-integer end)))))
         (at (sum-line-at line)))
    (format nil "~Afor index in ~D..~A {~%~A    total_~D = total_~D +% list_~A[~A]~%~A}~%~%"
            space (sum-line-low line) last-index space at at (nth at kinds)
            (write-index (sum-line-away line)) space)))

(defun write-line-text (line kinds space)
  (etypecase line
    (sum-line (write-sum-line line kinds space))
    (carry-line
     (format nil "~Atotal_~D = total_~D +% wrap(total_~D, ~A)~%"
             space (carry-line-to line) (carry-line-to line) (carry-line-source line)
             (nth (carry-line-to line) kinds)))
    (block-line
     (let ((inner (join-texts
                   (loop with deeper = (format nil "~A~A" space
                                               (if (block-line-is-rounds line) "    " "        "))
                         for one in (block-line-lines line)
                         collect (write-line-text one kinds deeper)))))
       (if (block-line-is-rounds line)
           (format nil "~Afor _ in 1..~D {~%~A~A}~%~%" space (block-line-turns line) inner space)
           (format nil "~Awhen count & ~D {~%~A    0 -> none~%~A    _ -> {~%~A~A    }~%~A}~%~%"
                   space (block-line-turns line) space space inner space space))))))

(defstruct drawn-ends
  count
  other)

(defun find-end (end ends)
  (cond ((string= end "count") (drawn-ends-count ends))
        ((string= end "other") (drawn-ends-other ends))
        (t (parse-integer end))))

(defun follow-line (line kinds totals ends)
  "Does to the totals what the line does in Ves."
  (etypecase line
    (sum-line
     (let ((count (- (find-end (sum-line-end line) ends) (sum-line-low line)))
           (at (sum-line-at line)))
       (when (plusp count)
         (setf (aref totals at)
               (find-total (nth at kinds)
                           (aref totals at)
                           (+ (sum-line-low line) (sum-line-away line))
                           count)))))
    (carry-line
     (let ((to (carry-line-to line)))
       (setf (aref totals to)
             (narrow-value (+ (aref totals to) (aref totals (carry-line-source line)))
                           (nth to kinds)))))
    (block-line
     (when (or (block-line-is-rounds line)
               (logtest (drawn-ends-count ends) (block-line-turns line)))
       (dotimes (turn (if (block-line-is-rounds line) (block-line-turns line) 1))
         (dolist (one (block-line-lines line))
           (follow-line one kinds totals ends)))))))
