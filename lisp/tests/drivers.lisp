;;;; Checks of drivers that end with a fault.

(in-package :ves-base-tests)

(defun demand-stop (forms &rest parts)
  "The driver ends by itself with the code 2 and few lines, which have the parts in them."
  (let* ((outcome (run-small-driver forms :input "1" :seconds 100))
         (errors (outcome-errors outcome)))
    (demand-equal 2 (outcome-code outcome))
    (demand (<= 1 (length (split-lines errors)) 14) (format nil "~S has few lines" errors))

    (dolist (part parts)
      (demand (contains part errors) (format nil "~S has ~S in it" errors part)))))

(define-check "a fault prints its message and where it happened"
  (demand-stop "
(defun open-door (number)
  (error \"the door ~D is shut\" number)
  number)

(defun main ()
  (open-door 7)
  0)

(run-driver #'main)"
               "fault: the door 7 is shut" "in open-door 7" "in main"))

(define-check "faults of the system, of a job and before the main function"
  (demand-stop "(defun main () (car (read-from-string \"7\")) 0) (run-driver #'main)"
               "fault: The value")
  (demand-stop "(defun main () (no-such-function) 0) (run-driver #'main)" "NO-SUCH-FUNCTION")
  (demand-stop "(defun main () (run-jobs (lambda (number) (error \"no ~D\" number)) '(5)) 0)
                (run-driver #'main)"
               "1 of 1 jobs failed" "the job 5: no 5")
  (demand-stop "(defparameter *places* (read-text \"/no/file\"))" "cannot read /no/file"))

(define-check "a fault in recursion without an end"
  (demand-stop "(defun go-down (number) (1+ (go-down (1+ number))))
                (defun main () (go-down 1))
                (run-driver #'main)"
               "exhausted" "in go-down"))

(define-check "a main function that gives no exit code does not pass"
  (demand-stop "(defun main () (print-line \"all good\")) (run-driver #'main)" "gave NIL"))

(define-check "a function under a name of the base is a fault"
  (demand-stop "(defun run-jobs (number) number)" "violated"))

(define-check "a driver whose reader goes away ends"
  (with-work-folder (work)
    (let* ((driver (write-driver work "
(defun main ()
  (with-work-folder (work)
    (write-text (join-path work \"file\") \"\")
    (print-line \"~A\" work)
    (loop (print-line \"and on\"))))

(run-driver #'main)"))
           (outcome (run-program (list "sh" "-c" "sbcl --script \"$1\" 2>/dev/null | head -n 1" "sh"
                                       driver)
                                 :seconds 100)))
      (demand (not (outcome-timed-out outcome)) "it ends by itself")
      (demand (not (is-folder (string-right-trim '(#\Newline) (outcome-output outcome))))
              "its work folder is gone"))))
