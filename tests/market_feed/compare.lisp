;;;; Replays the same captures through the C feed and the Ves feed on five processors.
;;;; VES=<compiler> sbcl --script compare.lisp [SEEDS] needs gcc and qemu-user.

(load (merge-pathnames "build.lisp" *load-truename*))

(defparameter *packets* 2000)
(defparameter *workers* 4)

(defstruct run
  name
  words
  capture
  output)

(defun make-capture-starter (seed path &rest flags)
  (lambda ()
    (apply #'start-capture seed *packets* path flags)))

(defun make-captures (work seeds)
  "Makes a plain capture and one with short packets for each seed, and gives both lists."
  (let ((plain (loop for seed below seeds
                     collect (format nil "~Aplain_~D.cap" work seed)))
        (runts (loop for seed below seeds
                     collect (format nil "~Arunts_~D.cap" work seed))))
    (run-in-batches (append (loop for seed from 0
                                  for path in plain
                                  collect (make-capture-starter seed path))
                            (loop for seed from 1000
                                  for path in runts
                                  collect (make-capture-starter seed path "runts")))
                    *workers*)
    (values plain runts)))

(defun build-replays (work)
  "Builds the Ves replay for every target and gives pairs of target and program."
  (let ((folders (mapcar (lambda (target) (prepare-replay work target)) *targets*)))
    (wait-for-all (mapcar #'start-build folders))
    (mapcar (lambda (target folder) (list target (find-program folder))) *targets* folders)))

(defun list-runs (work replay programs plain runts)
  "C replays the plain captures, and every Ves replay replays all of them."
  (let ((runs (append (loop for capture in plain
                            collect (make-run :name "C" :words (list replay) :capture capture))
                      (loop for capture in (append plain runts)
                            append (loop for (target program) in programs
                                         collect (make-run :name target
                                                           :words (append (find-runner target)
                                                                          (list program))
                                                           :capture capture))))))
    (loop for run in runs
          for index from 0
          do (setf (run-output run) (format nil "~Arun_~D.out" work index)))
    runs))

(defun start-run (run)
  (start-program (append (run-words run) (list (run-capture run))) :output (run-output run)))

(defun agrees-with-model (run)
  (equalp (read-bytes (run-output run))
          (read-bytes (concatenate 'string (run-capture run) ".expected"))))

(defun judge-runs (runs)
  "Runs every replay, a few at a time, and gives a line for each one that differs from the model."
  (run-in-batches (mapcar (lambda (run) (lambda () (start-run run))) runs) *workers*)
  (loop for run in runs
        unless (agrees-with-model run)
          collect (format nil "~A differs on ~A"
                          (run-name run)
                          (file-namestring (run-capture run)))))

(defun find-largest-overread (overread)
  "The largest packet size at which the C version reads past the end."
  (loop for line in (uiop:split-string (uiop:run-program (list overread) :output :string)
                                       :separator '(#\Newline))
        when (search "past the end" line)
          maximize (parse-integer line :junk-allowed t)))

(defun print-results (runs seeds failures overread)
  (format t "~D replays of ~D captures, each with ~D packets of a damaged feed~%"
          (length runs) (* 2 seeds) *packets*)

  (dolist (failure failures)
    (format t "FAIL ~A~%" failure))

  (unless failures
    (format t "every replay writes the bytes of the model, so Ves and C agree~%"))

  (format t "C reads past the end of every packet of 1 to ~D bytes~%"
          (find-largest-overread overread)))

(defun main (seeds)
  (let ((work (make-work-folder "market_feed")))
    (unwind-protect
         (let ((replay (build-c work "replay"))
               (overread (build-c work "overread"))
               (programs (build-replays work)))
           (multiple-value-bind (plain runts) (make-captures work seeds)
             (let* ((runs (list-runs work replay programs plain runts))
                    (failures (judge-runs runs)))
               (print-results runs seeds failures overread)

               (when failures
                 (uiop:quit 1)))))
      (remove-work-folder work))))

(main (if (second sb-ext:*posix-argv*) (parse-integer (second sb-ext:*posix-argv*)) 8))
