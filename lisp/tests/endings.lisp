;;;; Checks that a program ends with all it started.

(in-package :ves-base-tests)

(defun list-children (path)
  "The process numbers that a script wrote into the file."
  (mapcar #'parse-integer (split-words (read-text path))))

(defun demand-ended (path count)
  (let ((children (list-children path)))
    (demand-equal count (length children))
    (sleep 1/10)

    (dolist (child children)
      (demand (not (does-run child)) (format nil "process ~D has ended" child)))))

(define-check "the time runs out"
  (let* ((outcome nil)
         (seconds (measure-seconds (lambda ()
                                     (setf outcome (run-shell "echo early; exec sleep 30"
                                                              :seconds 0.5))))))
    (demand (outcome-timed-out outcome) "the outcome says so")
    (demand-equal 15 (outcome-signal outcome))
    (demand-equal (format nil "early~%") (outcome-output outcome))
    (demand (<= 1/2 seconds 4) (format nil "it takes about half a second, and not ~,1F" seconds))))

(define-check "a program that ends in time does not run out of it"
  (demand (not (outcome-timed-out (run-program '("true") :seconds 60))) "true is quick enough"))

(define-check "a program that ignores the end signal is killed"
  (let ((outcome (run-shell "trap '' TERM; echo here; while :; do sleep 0.1; done"
                            :seconds 0.5)))
    (demand (outcome-timed-out outcome) "the time ran out")
    (demand-equal 9 (outcome-signal outcome))
    (demand-equal (format nil "here~%") (outcome-output outcome))))

(define-check "the children end when the time runs out"
  (with-work-folder (work)
    (let ((path (join-path work "children")))
      (run-program (list "sh" "-c" "sleep 60 & echo $! >> \"$1\"
                                    (trap '' TERM; echo $(exec sh -c 'echo $PPID') >> \"$1\"
                                     while :; do sleep 0.2; done) &
                                    timeout 60 sleep 61 & echo $! >> \"$1\"
                                    wait"
                         "sh" path)
                   :seconds 1)
      (demand-ended path 3))))

(defun check-left-behind (outputs)
  "The script leaves a child whose outputs go where the text says."
  (with-work-folder (work)
    (let* ((path (join-path work "children"))
           (script (format nil "sleep 60 ~A & echo $! >> \"$1\"; echo done" outputs))
           (outcome nil)
           (seconds (measure-seconds
                     (lambda ()
                       (setf outcome (run-program (list "sh" "-c" script "sh" path)))))))
      (demand-equal (format nil "done~%") (outcome-output outcome))
      (demand-equal 0 (outcome-code outcome))
      (demand (< seconds 20) "the driver does not wait for the child")
      (demand-ended path 1))))

(define-check "what a program leaves behind ends with it"
  (check-left-behind "")
  (check-left-behind "> /dev/null 2>&1"))

(define-check "a child in a session of its own does not hold the driver"
  (let* ((outcome nil)
         (seconds (measure-seconds
                   (lambda ()
                     (setf outcome (run-shell "setsid sleep 25 & sleep 0.3; echo done"))))))
    (demand-equal (format nil "done~%") (outcome-output outcome))
    (demand (< seconds 15) "the driver does not wait for the child")))

(define-check "a way out of the body ends the program"
  (with-work-folder (work)
    (let ((path (join-path work "children"))
          (words '("sh" "-c" "echo $$ >> \"$1\"; echo line; exec sleep 60" "sh")))
      (block body
        (with-program (program (append words (list path)))
          (read-output-line program)
          (return-from body)))

      (block lines
        (run-program (append words (list path))
                     :take-line (lambda (line)
                                  (declare (ignore line))

                                  (return-from lines))))

      (ignore-errors
       (run-program (append words (list path))
                    :take-line (lambda (line)
                                 (error "no use for ~A" line))))

      (block error-lines
        (run-program (list "sh" "-c" "echo $$ >> \"$1\"; echo line >&2; exec sleep 60" "sh" path)
                     :take-error-line (lambda (line)
                                        (declare (ignore line))

                                        (return-from error-lines))))

      (demand-ended path 4))))
