;;;; Stands for a shell: starts a program that writes to a file, prints its number, and ends when a
;;;; line comes or its input ends: sbcl --script start_and_wait.lisp FILE PROGRAM [WORD ...]

(destructuring-bind (file program . words) (rest sb-ext:*posix-argv*)
  (let ((process (sb-ext:run-program program words
                                     :input nil
                                     :output file
                                     :if-output-exists :supersede
                                     :error :output
                                     :wait nil)))
    (format t "~D~%" (sb-ext:process-pid process))
    (finish-output)
    (read-line *standard-input* nil)))
