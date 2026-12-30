;;;; An old program and a later one on the same flash.

(in-package :journal-power)

(defun read-script (exploration state commands known)
  "The flash after a run that is not cut, and what may be held."
  (multiple-value-bind (events after judged) (run-script exploration state commands known)
    (declare (ignore events))

    (values after judged)))

(defun cut-rollback (bench name shape count)
  (let* ((old (find-version bench 1 shape))
         (new (find-version bench 2 shape))
         (last (+ 1000 count)))
    (flet ((for-later (held)
             (list (make-set (mapcar (lambda (value)
                                       (if (> value 50) value last))
                                     (first held))))))
      (multiple-value-bind (first-state first-known)
          (read-script (make-exploration old) (blank-state shape)
                       (append (list-looks 1) (list-stores 5)) (list-nothing 1))
        (multiple-value-bind (state later-known)
            (read-script (make-exploration new :strict nil) first-state
                         (append (list-looks 1) (list-stores count :first 1001)) first-known)
          (declare (ignore later-known))

          (let ((known (list (add-to-set 0 (first first-known))))
                (commands (append (list-looks 1) (list-stores 4 :first 51))))
            (+ (cut-run bench
                        (format nil "rollback after ~D commits ~A" count name)
                        (make-exploration old :later new)
                        state (list-looks 1) known :move #'for-later)
               (cut-run bench
                        (format nil "commits after a rollback, ~D before it, ~A" count name)
                        (make-exploration old :strict nil)
                        state commands known)
               (cut-run bench
                        (format nil "the later program after them, ~D before the rollback, ~A"
                                count name)
                        (make-exploration old :later new :strict nil)
                        state commands known :move #'for-later))))))))

(defun test-rollback (bench)
  "The old program starts again on what a later one wrote, and then the later one comes back."
  (loop for (name . shape) in (apply #'list-chips bench *several-chips*)
        sum (loop for count in (list 3
                                     (- (count-places-of-sector shape) 3)
                                     (+ (count-places-of-sector shape) 2))
                  sum (cut-rollback bench name shape count))))

(defun cut-after-stranger (bench name shape old new count)
  (multiple-value-bind (first-state known)
      (read-script (make-exploration old) (blank-state shape)
                   (append (list-looks 1) (list-stores 5)) (list-nothing 1))
    (let ((state (read-script (make-exploration new :strict nil) first-state
                              (append (list-looks 1) (list-stores count :first 1001))
                              (list-nothing 1))))
      (cut-run bench
               (format nil "after a stranger with ~D commits ~A" count name)
               (make-exploration old :strict nil)
               state
               (append (list-looks 1) (list-stores 3 :first 51))
               known))))

(defun test-strangers (bench)
  "A later program can't read the record of the old one and keeps its own. The old one starts again
and finds its own last value."
  (loop for (name . shape) in (apply #'list-chips bench *several-chips*)
        sum (let ((old (find-version bench 1 shape))
                  (new (find-program bench "stranger" shape (list (stranger-journal)))))
              (loop for count in '(0 1 3)
                    sum (cut-after-stranger bench name shape old new count)))))

(defun widen-shape (chip)
  (make-shape (shape-unit chip)
              (if (< (shape-unit chip) 16) 1024 4096)
              (shape-count chip)
              :repeats (shape-repeats chip)))

(defun find-guest-and-host (bench shape)
  "The old program, and a later one whose records are longer. Both have a second journal."
  (let ((counts (plain-journal "Counts")))
    (values (find-program bench "guest" shape (list (plain-journal) counts))
            (find-program bench "host" shape (list (longer-journal) counts)))))

(defun cut-guest (bench name shape old new first-count later-count)
  (multiple-value-bind (first-state first-known)
      (read-script (make-exploration old :journals 2 :strict nil) (blank-state shape)
                   (append (list-looks 2)
                           (list-stores first-count)
                           (list-stores 1 :owner 1 :first 7))
                   (list-nothing 2))
    (multiple-value-bind (state known)
        (read-script (make-exploration new :journals 2 :strict nil) first-state
                     (append (list-looks 2) (list-stores later-count :first 1001))
                     first-known)
      (let* ((last (first known))
             (read (started-events (run-one-start old state (list-looks 2))))
             (own (list (third (nth (- (length read) 4) read))))
             (commands (append (list-looks 2)
                               (list-stores (* 3 (count-places-of-sector shape))
                                            :owner 1 :first 100)))
             (title (format nil "~A, ~D and ~D commits before" name first-count later-count)))
        (+ (cut-run bench
                    (format nil "guest, ~A" title)
                    (make-exploration old :journals 2 :strict nil)
                    state commands (list own (second known)))
           (cut-run bench
                    (format nil "host after a guest, ~A" title)
                    (make-exploration old :journals 2 :later new :strict nil)
                    state commands (list own (second known))
                    :move (lambda (held)
                            (list last (second held)))))))))

(defun test-guests (bench)
  "An old program starts on the longer records of a later one and commits another journal, over
turns of the sectors. Each program finds its own last value of the first journal again."
  (loop for (name . chip) in (apply #'list-chips bench *several-chips*)
        sum (let ((shape (widen-shape chip)))
              (multiple-value-bind (old new) (find-guest-and-host bench shape)
                (loop for (first-count later-count)
                        in (list (list 0 3)
                                 (list 3 3)
                                 (list 3 (* 2 (count-places-of-sector shape 28))))
                      sum (cut-guest bench name shape old new first-count later-count))))))
