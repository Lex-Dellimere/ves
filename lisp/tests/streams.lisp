;;;; Checks of outputs that are read while the program runs.

(in-package :ves-base-tests)

(defun gather-lines (words &rest options)
  (let ((lines nil))
    (apply #'run-program words :take-line (lambda (line) (push line lines)) options)

    (reverse lines)))

(define-check "lines come one by one, the last also without an end"
  (demand-equal (list "one" "" "ü" (format nil "four~C" #\Return) "five")
                (gather-lines '("printf" "one\\n\\nü\\nfour\\r\\nfive")))
  (demand-equal '("one") (gather-lines '("printf" "one\\n")))
  (demand-equal nil (gather-lines '("true"))))

(define-check "a line that is no UTF-8"
  (demand-equal (list "ok" (coerce '(#\a #\ufffd #\b) 'string) "ok")
                (gather-lines '("printf" "ok\\na\\377b\\nok\\n"))))

(define-check "a line of 3 MB between short ones"
  (demand-equal '(1 3000000 1)
                (mapcar #'length
                        (gather-lines '("sh" "-c" "echo a; head -c 3000000 /dev/zero; echo; echo b"
                                        )))))

(define-check "a million lines, each right"
  (let ((next 0))
    (run-program '("seq" "0" "999999")
                 :take-line (lambda (line)
                              (unless (= (parse-integer line) next)
                                (error "line ~D is ~A" next line))

                              (incf next)))
    (demand-equal 1000000 next)))

(define-check "pieces make the whole"
  (let* ((pieces nil)
         (outcome (run-program '("seq" "1" "200000")
                               :take-piece (lambda (piece) (push piece pieces)))))
    (demand (> (length pieces) 1) "there is more than one piece")
    (demand-equal "" (outcome-output outcome))
    (demand-equal (outcome-output (run-program '("seq" "1" "200000")))
                  (join-texts (mapcar #'decode-text (reverse pieces))))))

(define-check "the errors come in lines, and the output stays whole"
  (let* ((lines nil)
         (outcome (run-shell "echo one; echo 'first ü' >&2; echo two; printf '\\nlast' >&2"
                             :take-error-line (lambda (line) (push line lines)))))
    (demand-equal '("first ü" "" "last") (reverse lines))
    (demand-equal (format nil "one~%two~%") (outcome-output outcome))
    (demand-equal "" (outcome-errors outcome))))

(define-check "150 MB of errors go by in pieces beside a whole answer"
  (let* ((size 0)
         (outcome (run-shell "head -c 150000000 /dev/zero >&2 & seq 1 200000; wait"
                             :take-error-piece (lambda (piece) (incf size (length piece))))))
    (demand-equal 150000000 size)
    (demand-equal (outcome-output (run-program '("seq" "1" "200000"))) (outcome-output outcome))
    (demand-equal "" (outcome-errors outcome))))

(define-check "output and errors each go to their own function"
  (let ((output-lines nil)
        (error-lines nil))
    (run-shell "seq 1 3; seq 4 6 >&2"
               :take-line (lambda (line) (push line output-lines))
               :take-error-line (lambda (line) (push line error-lines)))
    (demand-equal '("1" "2" "3") (reverse output-lines))
    (demand-equal '("4" "5" "6") (reverse error-lines))))

(define-check "errors go by while the driver talks with the program"
  (let ((lines nil))
    (with-program (program '("sh" "-c" "seq 1 100000 >&2; echo ready; read a; echo \"got $a\"")
                           :take-error-line (lambda (line) (push line lines)))
      (demand-equal "ready" (read-output-line program :seconds 60))
      (send-input program (format nil "one~%"))
      (demand-equal (format nil "got one~%") (outcome-output (finish-program program))))

    (demand-equal 100000 (length lines))
    (demand-equal "100000" (first lines))))

(define-check "errors without an end are a fault that names the option for them"
  (demand-fault "take-error-line or take-error-piece" (lambda () (run-shell "yes >&2"))))

(define-check "joined errors have no function of their own"
  (demand-fault "join-errors puts the errors into the output, so take-error-line would get none"
                (lambda () (run-program '("true") :join-errors t :take-error-line #'identity)))
  (demand-fault "take-error-piece would get none"
                (lambda ()
                  (with-program (program '("true") :join-errors t :take-error-piece #'identity)
                    (finish-program program)))))

(define-check "a talk with a program"
  (with-program (program '("sh" "-c" "echo ready; read a; echo \"got $a\"; read b; echo \"$b\";
                                      cat; exit 3"))
    (demand-equal "ready" (read-output-line program :seconds 20))
    (send-input program (format nil "one ü~%"))
    (demand-equal "got one ü" (read-output-line program :seconds 20))
    (send-input program (format nil "two~%three~%"))
    (demand-equal "two" (read-output-line program :seconds 20))
    (close-input program)

    (let ((outcome (finish-program program)))
      (demand-equal (format nil "three~%") (outcome-output outcome))
      (demand-equal 3 (outcome-code outcome)))))

(define-check "a talk of 3 MB each way does not block"
  (with-program (program '("cat"))
    (send-input program (make-string 3000000 :initial-element #\y))
    (close-input program)
    (demand-equal 3000000 (length (outcome-output (finish-program program))))))

(define-check "waiting for a line or a piece has an end"
  (with-program (program '("sh" "-c" "echo one; exec sleep 30"))
    (demand-equal "one" (read-output-line program))
    (demand-fault "gave no line in 0.2 seconds" (lambda ()
                                                  (read-output-line program :seconds 0.2)))
    (demand-equal #() (read-output-piece program :seconds 0.1)))

  (with-program (program '("echo" "one"))
    (demand-equal (format nil "one~%") (decode-text (read-output-piece program)))
    (demand-equal nil (read-output-piece program))
    (demand-equal nil (read-output-line program))))
