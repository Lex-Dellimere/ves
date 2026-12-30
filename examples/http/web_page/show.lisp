;;;; Lets a browser on this computer reach the page of the board: show.lisp [PORT], until Ctrl C.

(require :sb-posix)

(defparameter *folder* (directory-namestring *load-truename*))
(defparameter *program* (concatenate 'string *folder* "desk/build/program"))
(defparameter *usual-port* "/dev/ttyACM0")

(defun stop-with (message)
  (format *error-output* "~A~%" message)
  (sb-ext:exit :code 1 :abort t))

(defun is-character-device (path)
  (handler-case
      (let ((mode (sb-posix:stat-mode (sb-posix:stat path))))
        (= (logand mode sb-posix:s-ifmt) sb-posix:s-ifchr))

    (sb-posix:syscall-error () nil)))

(defun check-parts (port)
  (unless (is-character-device port)
    (stop-with (format nil "There is no ~A. ls /dev/ttyACM* lists the ports." port)))

  (unless (probe-file *program*)
    (stop-with "Build the program for the computer first: step 1.")))

(defun prepare-port (port)
  "Lets every byte pass as it is, and lets a read end at once when nothing has come."
  (let ((stty (sb-ext:run-program
               "stty"
               (list "-F" port "raw" "-echo" "min" "0" "time" "0")
               :search t
               :error t)))

    (unless (zerop (sb-ext:process-exit-code stty))
      (sb-ext:exit :code 1 :abort t))))

(defun start-program (port)
  (sb-ext:run-program
   *program*
   nil
   :input port
   :output port
   :if-output-exists :append
   :error t
   :wait nil))

(defun wait-for-end (process)
  "Gives the exit code of the program. Ctrl C ends it too."
  (handler-case (sb-ext:process-wait process)
    (sb-sys:interactive-interrupt ()
      (sb-ext:process-kill process sb-posix:sigint)
      (sb-ext:process-wait process)))

  (sb-ext:process-exit-code process))

(defun main ()
  (let ((port (or (second sb-ext:*posix-argv*) *usual-port*)))
    (check-parts port)
    (prepare-port port)
    (sb-ext:exit :code (wait-for-end (start-program port)) :abort t)))

(main)
