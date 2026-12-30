;;;; Takes the measurements of the board into readings.csv beside this file: take.lisp [PORT].

(require :sb-posix)

(defparameter *folder* (directory-namestring *load-truename*))
(defparameter *program* (concatenate 'string *folder* "desk/build/program"))
(defparameter *readings* (concatenate 'string *folder* "readings.csv"))
(defparameter *usual-port* "/dev/ttyACM0")
(defparameter *heading* "time,store,number,start,seconds,degrees")
(defparameter *seconds-before-1970* (encode-universal-time 0 0 0 1 1 1970 0))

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

(defun add-line (line)
  (with-open-file (file *readings*
                        :direction :output
                        :if-exists :append
                        :if-does-not-exist :create)
    (write-line line file)))

(defun ends-with-line ()
  (with-open-file (file *readings* :element-type '(unsigned-byte 8))
    (let ((size (file-length file)))
      (or (zerop size)
          (progn
            (file-position file (1- size))
            (= (read-byte file) 10))))))

(defun prepare-readings ()
  "A line that was cut stays alone, so the next reading begins a line of its own."
  (cond
    ((not (probe-file *readings*)) (add-line *heading*))
    ((not (ends-with-line)) (add-line ""))))

(defun is-reading (line)
  "A whole line ends with a temperature that has two digits behind its point."
  (let ((size (length line)))
    (and (> size 2)
         (char= (char line (- size 3)) #\.)
         (digit-char-p (char line (- size 2)))
         (digit-char-p (char line (- size 1))))))

(defun find-last-reading ()
  (with-open-file (file *readings*)
    (loop with last-reading = ""
          for line = (read-line file nil)
          while line
          when (is-reading line)
            do (setf last-reading line)
          finally (return last-reading))))

(defun count-minutes-east ()
  "How far the clock of this computer is ahead of UTC."
  (multiple-value-bind (second minute hour day month year weekday is-summer zone)
      (get-decoded-time)
    (declare (ignore second minute hour day month year weekday))
    (round (* 60 (- (if is-summer 1 0) zone)))))

(defun make-time-stamp ()
  "The seconds since 1970 and the time zone, such as 1766520000+1100."
  (let ((minutes (count-minutes-east))
        (seconds (- (get-universal-time) *seconds-before-1970*)))

    (multiple-value-bind (hours rest) (floor (abs minutes) 60)
      (format nil "~D~:[+~;-~]~2,'0D~2,'0D" seconds (minusp minutes) hours rest))))

(defun start-program (port last-reading)
  (sb-ext:run-program
   *program*
   (list last-reading (make-time-stamp))
   :input port
   :output port
   :if-output-exists :append
   :error :stream
   :wait nil))

(defun keep-lines (process)
  "Shows each line that the program writes, and adds it to the file."
  (loop for line = (read-line (sb-ext:process-error process) nil)
        while line
        do (write-line line)
           (finish-output)
           (add-line line)))

(defun take-readings (process)
  "Ctrl C ends the program, and what it has written until then is kept."
  (handler-case (keep-lines process)
    (sb-sys:interactive-interrupt ()
      (sb-ext:process-kill process sb-posix:sigint)
      (keep-lines process)))

  (sb-ext:process-wait process)
  (sb-ext:process-exit-code process))

(defun main ()
  (let ((port (or (second sb-ext:*posix-argv*) *usual-port*)))
    (check-parts port)
    (prepare-port port)
    (prepare-readings)

    (let ((process (start-program port (find-last-reading))))
      (sb-ext:exit :code (take-readings process) :abort t))))

(main)
