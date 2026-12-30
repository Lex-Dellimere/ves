;;;; The commits that the build promises for a region, against the erases of a long run.

(in-package :journal-power)

(defparameter *claims* "
} $ {
    period 1s
    lifetime 60000
}
")

(defparameter *promise*
  (concatenate 'string
               "in (\\d+) years[^$]*?stands (\\d+) commits: (\\d+) sectors, each erased (\\d+) "
               "times, for (\\d+) commits"))

(defstruct promise
  "What V0429 gives: the years, commits, sectors, erases and commits for each erase."
  years
  commits
  sectors
  endurance
  taken)

(defun claim-lifetime (journal)
  "The journal with a claim about its first type that no flash keeps."
  (let* ((text (journal-text journal))
         (end-of-type (format nil "~%}~%"))
         (place (search end-of-type text)))
    (make-journal (journal-name journal)
                  (concatenate 'string
                               (subseq text 0 place)
                               *claims*
                               (subseq text (+ place (length end-of-type))))
                  (journal-store journal))))

(defun read-promise (message)
  (let ((match (find-match *promise* message)))
    (unless match
      (stop-run "~A" message))

    (destructuring-bind (years commits sectors endurance taken)
        (mapcar #'parse-integer (rest match))
      (make-promise :years years
                    :commits commits
                    :sectors sectors
                    :endurance endurance
                    :taken taken))))

(defun find-promise (bench shape journals)
  (handler-case (build-program (bench-folder bench) (bench-work bench) "timed" shape
                               (spell-program (mapcar #'claim-lifetime journals)))
    (build-failed (fault)
      (return-from find-promise (read-promise (failure-reason fault)))))

  (fail-wrong "a lifetime of 60000 years builds"))

(defun list-wear-commands (turn journals)
  (append (if (= turn 1)
              (list-looks journals)
              (list (list +recover+ 0)))
          (loop for index below 400
                append (list-stores 1
                                    :owner (mod index journals)
                                    :first (+ (* turn 10000) index)))))

(defun count-erases (program shape journals)
  "The erases of each sector in a long run."
  (let ((state (blank-state shape))
        (erases (make-list (shape-count shape) :initial-element 0)))
    (loop for turn from 1 below 20
          do (let ((start (run-one-start program state (list-wear-commands turn journals))))
               (setf state (started-after start))

               (dolist (event (started-events start))
                 (when (= (event-kind event) +erase+)
                   (incf (nth (floor (event-at event) (shape-sector shape)) erases))))))

    erases))

(defun judge-wear (name journals promise erases)
  "Prints the line of one run and returns 1 if the promise does not hold."
  (let* ((commits (promise-commits promise))
         (each (/ commits (* (promise-sectors promise) 10000)))
         (measured (/ (* 19 400) (reduce #'+ erases)))
         (is-sum (= commits (* (promise-sectors promise)
                               (promise-endurance promise)
                               (promise-taken promise))))
         (is-held (and is-sum
                       (> measured (* each 95/100))
                       (<= (- (reduce #'max erases) (reduce #'min erases)) 1)
                       (= (promise-years promise)
                          (floor commits (* journals (+ 31557600 1)))))))
    (print-now "wear ~A, ~D journals: ~D commits in a sector, ~D commits promised for each erase, ~
                ~,2F measured, erases [~{~D~^, ~}], ~D commits in all~A"
               name journals (promise-taken promise) (round each) measured erases commits
               (if is-held "" ", WRONG"))

    (if is-held 0 1)))

(defun wear-journals (bench name chip journals)
  (let* ((shape (make-shape (shape-unit chip)
                            (* (shape-sector chip) journals)
                            (shape-count chip)
                            :repeats (shape-repeats chip)
                            :piece (shape-piece chip)))
         (made (mapcar #'plain-journal (subseq '("Settings" "Counts" "Table") 0 journals)))
         (promise (find-promise bench shape made))
         (program (find-program bench (format nil "wear_~D" journals) shape made)))
    (judge-wear name journals promise (count-erases program shape journals))))

(defun test-wear (bench)
  "The commits that the build promises for a region, against the erases of a long run."
  (loop for (name . chip) in (list-chips bench)
        sum (prog1 (loop for journals in '(1 3)
                         sum (wear-journals bench name chip journals))
              (close-bench bench))))
