;;;; Checks of a program that runs to its end: words, input, output, folder, environment, limits.

(in-package :ves-base-tests)

(define-check "words reach the program as they are"
  (let ((words '("a b" "" "*" "$HOME" "'\"\\" "ü €" "--x=1" "line
two")))
    (demand-equal (format nil "~{<~A>~%~}" words)
                  (outcome-output (run-program (list* "printf" "<%s>\\n" words))))))

(define-check "the exit code comes back"
  (let ((outcome (run-shell "exit 7")))
    (demand-equal 7 (outcome-code outcome))
    (demand-equal nil (outcome-signal outcome))
    (demand (not (has-succeeded outcome)) "code 7 is no success"))

  (demand (has-succeeded (run-program '("true"))) "true succeeds"))

(define-check "the signal that ended a program comes back"
  (let ((outcome (run-shell "kill -SEGV $$")))
    (demand-equal nil (outcome-code outcome))
    (demand-equal 11 (outcome-signal outcome))
    (demand (not (outcome-timed-out outcome)) "no time ran out")))

(define-check "both outputs come back apart, or joined in their order"
  (let ((outcome (run-shell "echo one; echo two >&2; echo three")))
    (demand-equal (format nil "one~%three~%") (outcome-output outcome))
    (demand-equal (format nil "two~%") (outcome-errors outcome)))

  (let ((outcome (run-shell "echo one; echo two >&2; echo three" :join-errors t)))
    (demand-equal (format nil "one~%two~%three~%") (outcome-output outcome))
    (demand-equal "" (outcome-errors outcome))))

(define-check "input goes in as text and as bytes"
  (demand-equal "ü and €" (outcome-output (run-program '("cat") :input "ü and €")))

  (let ((bytes (coerce (loop for byte below 256 collect byte) '(vector (unsigned-byte 8)))))
    (demand-equal bytes (outcome-output (run-program '("cat") :input bytes :form :bytes))))

  (demand-equal "" (outcome-output (run-program '("cat")))))

(define-check "20 MB go in and come out at the same time"
  (let* ((size 20000000)
         (bytes (make-array size :element-type '(unsigned-byte 8) :initial-element 65)))
    (setf (aref bytes 12345678) 66)
    (demand-equal bytes (outcome-output (run-program '("cat") :input bytes :form :bytes)))))

(define-check "a program that stops reading does not end the driver"
  (let ((text (make-string 5000000 :initial-element #\x)))
    (demand-equal "x" (outcome-output (run-program '("head" "-c" "1") :input text)))
    (demand (has-succeeded (run-program '("true") :input text)) "true succeeds")))

(define-check "50 MB on both outputs"
  (let ((outcome (run-shell "head -c 50000000 /dev/zero & head -c 50000000 /dev/zero >&2; wait"
                            :form :bytes)))
    (demand-equal 50000000 (length (outcome-output outcome)))
    (demand-equal 50000000 (length (outcome-errors outcome)))))

(define-check "an output without an end is a fault, and no full memory"
  (demand-fault "take-line" (lambda () (run-program '("yes")))))

(define-check "bytes that are no UTF-8"
  (demand-equal #(255 0 65)
                (outcome-output (run-program '("printf" "\\377\\000A") :form :bytes)))
  (demand-equal (coerce '(#\ufffd #\A) 'string)
                (outcome-output (run-program '("printf" "\\377A")))))

(define-check "the folder of the program"
  (with-work-folder (work)
    (let ((folder (make-folder (join-path work "a b ü"))))
      (demand-equal (format nil "~A~%" (real-path folder))
                    (outcome-output (run-program '("pwd" "-P") :folder folder))))

    (demand-fault "no such place" (lambda ()
                                    (run-program '("true")
                                                 :folder (join-path work "no such place"))))))

(define-check "a program that is not there is a fault with its name"
  (demand-fault "start no_such_program: No such file"
                (lambda () (run-program '("no_such_program" "x")))))

(define-check "the environment is set, changed, removed and else kept"
  (demand-equal (format nil "one two,,~A~%" (sb-ext:posix-getenv "PATH"))
                (outcome-output (run-shell "echo \"$GIVEN,$HOME,$PATH\""
                                           :environment '(("GIVEN" . "one two") ("HOME"))))))

(define-check "the stack is as given, and the driver keeps its own"
  (flet ((read-limit (&rest options)
           (string-trim '(#\Newline) (outcome-output (apply #'run-shell "ulimit -s" options)))))
    (let ((usual (read-limit)))
      (demand-equal "16384" (read-limit :stack (* 16384 1024)))
      (demand-equal "unlimited" (read-limit :stack :unlimited))
      (demand-equal usual (read-limit)))))

(define-check "the stack of one program does not reach another that starts beside it"
  (let ((wanted (loop repeat 100 append '("unlimited" "8192"))))
    (demand-equal wanted
                  (run-jobs (lambda (limit)
                              (string-trim '(#\Newline)
                                           (outcome-output
                                            (run-shell "ulimit -s"
                                                       :stack (if (string= limit "unlimited")
                                                                  :unlimited
                                                                  nil)))))
                            wanted
                            :jobs 4))))

(define-check "a limit on the processor time"
  (demand-equal 24 (outcome-signal (run-shell "while :; do :; done"
                                              :processor-seconds 1
                                              :seconds 60))))

(define-check "a program inherits no signals and no descriptors"
  (let ((status (outcome-output (run-program '("cat" "/proc/self/status")))))
    (dolist (name '("SigIgn:" "SigBlk:"))
      (demand (contains (format nil "~A~A0000000000000000" name #\Tab) status)
              (format nil "~A is empty" name))))

  (demand-equal '("0" "1" "2" "3")
                (split-words (outcome-output (run-program '("ls" "/proc/self/fd"))))))

(define-check "100 programs leave no descriptor open"
  (flet ((count-descriptors ()
           (parse-integer
            (outcome-output (run-small-driver
                             "(dotimes (index 100)
                                (run-program '(\"true\") :input \"x\")
                                (ignore-errors (run-program '(\"no_such_program\"))))
                              (format t \"~D\" (length (directory \"/proc/self/fd/*\"
                                                                :resolve-symlinks nil)))")))))
    (demand (< (count-descriptors) 12) "fewer than 12 descriptors are open")))

(define-check "a handed descriptor comes to the program as number 3"
  (with-work-folder (folder)
    (let ((path (join-path folder "handed")))
      (write-text path "through three")
      (with-open-file (stream path)
        (demand-equal "through three"
                      (outcome-output (run-shell "cat <&3"
                                                 :handed-descriptor (sb-sys:fd-stream-fd
                                                                     stream))))))))
