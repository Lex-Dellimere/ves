;;;; Counts the instructions that the C feed and the Ves feed take for each message of a clean feed.
;;;; VES=<compiler> sbcl --script measure.lisp needs gcc, valgrind and qemu-user.

(load (merge-pathnames "build.lisp" *load-truename*))

(defparameter *feed-function* "receive_packet")

(defparameter *caller-function* "replay_capture")

(defun read-symbols (program)
  "The start and the name of each function of a program, in the order of their addresses."
  (let ((rows '()))
    (dolist (line (uiop:split-string (uiop:run-program (list "nm" "-n" program) :output :string)
                                     :separator '(#\Newline)))
      (let ((words (remove "" (uiop:split-string line) :test #'string=)))
        (when (= (length words) 3)
          (let ((start (parse-integer (first words) :radix 16)))
            (push (cons (- start (mod start 2)) (third words)) rows)))))
    (coerce (reverse rows) 'vector)))

(defun find-function (symbols place)
  "The name of the function whose code holds the place."
  (let ((low 0)
        (high (1- (length symbols))))
    (loop while (< low high)
          do (let ((middle (ceiling (+ low high) 2)))
               (if (<= (car (aref symbols middle)) place)
                   (setf low middle)
                   (setf high (1- middle)))))
    (cdr (aref symbols low))))

(defun read-traced-place (line)
  "The address in a line of QEMU's exec trace, which stands between its first two slashes."
  (let* ((first (position #\/ line))
         (second (and first (position #\/ line :start (1+ first)))))
    (and second (parse-integer line :start (1+ first) :end second :radix 16))))

(defun count-inside-feed (trace symbols)
  "Counts the traced instructions from each entry to the feed until the run is back in its caller,
so that the functions the feed calls count too."
  (let ((count 0)
        (is-inside nil))
    (loop for line = (read-line trace nil)
          while line
          do (let ((place (read-traced-place line)))
               (when place
                 (let ((name (find-function symbols place)))
                   (cond ((string= name *feed-function*) (setf is-inside t))
                         ((string= name *caller-function*) (setf is-inside nil)))

                   (when is-inside
                     (incf count))))))
    count))

(defun count-with-qemu (target program capture)
  "Runs the program under QEMU and counts the instructions it runs inside the feed."
  (let* ((symbols (read-symbols program))
         (runner (or (find-runner target) '("qemu-x86_64")))
         (traced (start-program (append runner (list "-one-insn-per-tb" "-d" "exec,nochain"
                                                     "-D" "/dev/stderr" program capture))
                                :error-output :stream))
         (count (with-open-stream (trace (uiop:process-info-error-output traced))
                  (count-inside-feed trace symbols))))
    (uiop:wait-process traced)

    count))

(defun split-words (line)
  (remove "" (uiop:split-string line) :test #'string=))

(defun read-inclusive-count (calls name)
  "The instructions that callgrind counted in a function and its callees."
  (let ((annotated (uiop:run-program (list "callgrind_annotate" "--inclusive=yes" calls)
                                     :output :string)))
    (dolist (line (uiop:split-string annotated :separator '(#\Newline)))
      (when (search name line)
        (return (parse-integer (remove #\, (first (split-words line)))))))))

(defun count-with-valgrind (work replay capture)
  "Runs the C replay under callgrind and gives the instructions of feed_receive."
  (let ((calls (concatenate 'string work "calls")))
    (uiop:run-program (list "valgrind" "--tool=callgrind"
                            (format nil "--callgrind-out-file=~A" calls) replay capture))
    (read-inclusive-count calls "feed_receive")))

(defun read-message-count (line)
  "The count of messages in the line of the capture maker: P packets, M messages stated, ..."
  (parse-integer (third (uiop:split-string line))))

(defun build-replays (work)
  (let ((folders (mapcar (lambda (target) (prepare-replay work target)) *targets*)))
    (wait-for-all (mapcar #'start-build folders))
    (mapcar #'find-program folders)))

(defun start-counts (programs capture)
  "Starts a thread for each target that counts the instructions of its replay."
  (mapcar (lambda (target program)
            (sb-thread:make-thread (lambda () (count-with-qemu target program capture))))
          *targets* programs))

(defun print-row (name count messages)
  (when (zerop count)
    (fail "~A ran no instruction inside the feed" name))

  (format t "~24A~8,1F~%" name (/ count messages)))

(defun main ()
  (let ((work (make-work-folder "market_speed")))
    (unwind-protect
         (let* ((replay (build-c work "replay"))
                (capture (concatenate 'string work "clean.cap"))
                (messages (read-message-count (make-capture 5 400 capture "clean")))
                (threads (start-counts (build-replays work) capture))
                (c-count (count-with-valgrind work replay capture)))
           (format t "instructions for each message of a clean feed of ~D messages~%" messages)
           (print-row "C with AVX2 on X86_64" c-count messages)

           (loop for target in *targets*
                 for thread in threads
                 do (print-row (format nil "Ves on ~A" (subseq target 5))
                               (sb-thread:join-thread thread)
                               messages)))
      (remove-work-folder work))))

(main)
