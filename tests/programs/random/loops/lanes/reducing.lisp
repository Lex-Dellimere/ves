;;;; Cuts a loop that differs down to a small one that still differs.

(defpackage :lanes-reducing
  (:use :cl :ves-base :lanes-nodes :lanes-text :lanes-judging)
  (:import-from :lanes-writer #:draw-lane-program)
  (:export #:cut-down))

(in-package :lanes-reducing)

(defparameter *leaf-words* '("name" "number" "item" "counter"))

(defun replace-at (items index new)
  (let ((changed (copy-list items)))
    (setf (nth index changed) new)

    changed))

(defun remove-at (items index)
  (append (subseq items 0 index) (nthcdr (1+ index) items)))

(defun list-sides (node)
  "The parts of a node that can stand in its place."
  (unless (or (is-word node "test") (is-word node "wrap"))
    (loop for part in (node-parts node)
          when (and (node-p part) (not (is-word part "number")))
            collect (if (string= (node-kind part) (node-kind node))
                        part
                        (new-node "wrap" (node-kind node) part)))))

(defun change-part (node index new)
  (apply #'new-node (node-word node) (node-kind node) (replace-at (node-parts node) index new)))

(defun list-simpler-nodes (node)
  "Each node that is smaller in one place."
  (unless (member (node-word node) *leaf-words* :test #'string=)
    (append (list-sides node)
            (loop for part in (node-parts node)
                  for index from 0
                  when (node-p part)
                    append (mapcar (lambda (simpler) (change-part node index simpler))
                                   (list-simpler-nodes part))))))

(defmacro changed-loop (loop-made &rest settings)
  "A copy of the loop with these places set."
  `(let ((changed (copy-lane-loop ,loop-made)))
     (setf ,@(loop for (reader value) on settings by #'cddr
                   collect (list reader 'changed)
                   collect value))

     changed))

(defun list-without-extras (loop-made)
  "The loop without one of the things that stand beside its totals."
  (append
   (when (lane-loop-store loop-made)
     (list (changed-loop loop-made lane-loop-store nil)))
   (when (lane-loop-search loop-made)
     (list (changed-loop loop-made lane-loop-search nil)))
   (when (lane-loop-moved loop-made)
     (list (changed-loop loop-made lane-loop-moved nil)))
   (when (plusp (lane-loop-kept loop-made))
     (list (changed-loop loop-made lane-loop-kept (floor (lane-loop-kept loop-made) 2))))
   (when (lane-loop-part-from loop-made)
     (list (changed-loop loop-made lane-loop-part-from nil)))
   (when (lane-loop-is-given loop-made)
     (let ((rounds (lane-loop-rounds loop-made)))
       (list (changed-loop loop-made
                           lane-loop-is-given nil
                           lane-loop-rounds (subseq rounds 0 1))
             (changed-loop loop-made
                           lane-loop-is-given nil
                           lane-loop-rounds (last rounds)))))))

(defun rebuild-total (total &key (first (total-first total)) (test (total-test total))
                             (new (total-new total)))
  (make-lane-total :name (total-name total) :first first :test test :new new))

(defun keeps-total (total node)
  (and (member (first (node-parts (total-name total))) (list-read-names node) :test #'string=)
       (not (equalp node (total-name total)))))

(defun list-smaller-totals (total)
  "The total with less in one of its places."
  (let ((name (total-name total))
        (test (total-test total)))
    (append
     (when test
       (list (rebuild-total total :test nil)))
     (unless (is-word (total-first total) "number")
       (list (rebuild-total total :first (new-node "number" (node-kind name) 0))))
     (loop for simpler in (list-simpler-nodes (total-new total))
           when (keeps-total total simpler)
             collect (rebuild-total total :new simpler))
     (when test
       (loop for simpler in (list-simpler-nodes test)
             collect (rebuild-total total :test simpler))))))

(defun list-loops-with-smaller-totals (loop-made)
  (let ((totals (lane-loop-totals loop-made)))
    (loop for total in totals
          for index from 0
          append (append
                  (when (rest totals)
                    (list (changed-loop loop-made lane-loop-totals (remove-at totals index))))
                  (loop for smaller in (list-smaller-totals total)
                        collect (changed-loop loop-made
                                              lane-loop-totals
                                              (replace-at totals index smaller)))))))

(defun list-loops-with-smaller-locals (loop-made)
  (let ((locals (lane-loop-locals loop-made)))
    (loop for local in locals
          for index from 0
          append (loop for simpler in (list-simpler-nodes (local-made local))
                       for new = (make-lane-local :name (local-name local) :made simpler)
                       collect (changed-loop loop-made
                                             lane-loop-locals
                                             (replace-at locals index new))))))

(defun list-shorter-loops (loop-made)
  "The loop with fewer rounds, or from zero."
  (append
   (when (= (length (lane-loop-rounds loop-made)) 1)
     (let ((rounds (first (lane-loop-rounds loop-made))))
       (loop for fewer in (list (floor rounds 2) (- rounds 8) (1- rounds))
             when (< 0 fewer rounds)
               collect (changed-loop loop-made lane-loop-rounds (list fewer)))))
   (when (plusp (lane-loop-start loop-made))
     (list (changed-loop loop-made lane-loop-start 0)))))

(defun list-smaller-loops (loop-made)
  (mapcar #'tidy-loop
          (append (list-without-extras loop-made)
                  (list-loops-with-smaller-totals loop-made)
                  (list-loops-with-smaller-locals loop-made)
                  (list-shorter-loops loop-made))))

(defstruct cut
  "Where the tries are built, and with what."
  bench
  folder
  fills
  lanes)

(defun check-loops (cut loops)
  (check-program (cut-bench cut)
                 (make-lane-program :loops loops :fills (cut-fills cut))
                 (cut-folder cut)
                 (cut-lanes cut)))

(defun find-first-wrong (cut loops)
  "The first of the loops that differs. They stand in one program where that builds."
  (multiple-value-bind (wrong message) (check-loops cut loops)
    (cond
      (wrong (nth (first (first wrong)) loops))
      ((or (string= message "") (= (length loops) 1)) nil)
      (t (let ((half (floor (length loops) 2)))
           (or (find-first-wrong cut (subseq loops 0 half))
               (find-first-wrong cut (nthcdr half loops))))))))

(defun find-smaller-wrong (cut loop-made)
  "The first smaller loop that still differs, sixteen in each program."
  (loop for tries on (list-smaller-loops loop-made) by (lambda (rest) (nthcdr 16 rest))
          thereis (find-first-wrong cut (subseq tries 0 (min 16 (length tries))))))

(defun print-cut (cut loop-made)
  (let ((wrong (check-loops cut (list loop-made))))
    (print-line "lanes ~a, rounds [~{~d~^, ~}]~%~a"
                (or (cut-lanes cut) "None")
                (lane-loop-rounds loop-made)
                (print-loop 0 loop-made))

    (loop for (nil wanted shown) in wrong
          for (rounds) in (list-calls loop-made)
          do (print-line "want ~d, have ~a, rounds ~d" wanted shown rounds))))

(defun cut-loop (cut loop-made)
  "Cuts the loop as long as it differs, and prints what is left."
  (let ((smallest (find-first-wrong cut (list loop-made))))
    (when smallest
      (loop for smaller = (find-smaller-wrong cut smallest)
            while smaller
            do (setf smallest smaller))

      (print-cut cut smallest))))

(defun cut-program (bench program folder sizes)
  "Cuts each loop of the program that differs with one of the sizes."
  (dolist (lanes sizes)
    (let ((cut (make-cut :bench bench
                         :folder folder
                         :fills (lane-program-fills program)
                         :lanes lanes)))
      (dolist (loop-made (lane-program-loops program))
        (cut-loop cut loop-made)))))

(defun cut-down (seed &key compiler keep target lanes &allow-other-keys)
  "Cuts the program of the seed down, in keep/cut_SEED if a folder to keep is named. Gives 0."
  (let ((own-target (find-target target)))
    (flet ((cut-in (folder)
             (cut-program (make-bench :compiler compiler :target own-target)
                          (draw-lane-program seed)
                          folder
                          (choose-sizes own-target lanes))))
      (if keep
          (cut-in (join-path keep (format nil "cut_~d" seed)))
          (with-work-folder (folder)
            (cut-in folder)))))

  0)
