;;;; The tests by their names, and how they run.

(in-package :card-tests)

(defparameter *tests*
  '(("shapes" test-shapes)
    ("formats" test-formats)
    ("folders" test-folders)
    ("power" test-power)
    ("damage" test-damage)
    ("traps" test-traps)
    ("driver" test-driver)
    ("disk" test-disk)
    ("boot" test-boot)
    ("linux" test-linux)
    ("board" test-board)))

(defun find-tests (names)
  "Gives the tests with these names, or all of them."
  (if (null names)
      *tests*
      (loop for name in names
            collect (or (assoc name *tests* :test #'string=)
                        (error "there is no test ~a" name)))))

(defun run-test (test seed rounds tally)
  (print-line (join-text "== " (first test)))

  (loop for (name faults) in (funcall (second test) seed rounds)
        do (count-outcome tally name faults)))

(defun run-tests (&key words seed rounds jobs)
  "Builds the program around the library and runs the tests. Gives the exit code."
  (setf *jobs* jobs)

  (let ((tests (find-tests words))
        (tally (make-tally)))
    (with-work-folder (folder)
      (setf *build-folder* folder)
      (build-tool)

      (dolist (test tests)
        (run-test test seed rounds tally)))

    (report-tally tally "tests of files on a card pass")))
