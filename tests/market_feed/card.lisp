;;;; Sends captures to the card of examples/market_feed in QEMU and compares its answers.
;;;; VES=<compiler> sbcl --script card.lisp [SEEDS] needs gcc and qemu-system-riscv64.

(load (merge-pathnames "build.lisp" *load-truename*))
(load (merge-pathnames "link.lisp" *load-truename*))

(defparameter *packets* 1500)
(defparameter *feed-port* 26400)

(defun start-card (program port log)
  (uiop:launch-program
   (list "qemu-system-riscv64" "-M" "virt" "-bios" "none" "-nographic"
         "-global" "virtio-mmio.force-legacy=false"
         "-device" "virtio-net-device,netdev=net,bus=virtio-mmio-bus.0"
         "-netdev" (format nil "user,id=net,hostfwd=udp:127.0.0.1:~D-:~D" port *feed-port*)
         "-kernel" program)
   :input nil
   :output log
   :error-output :output))

(defun wait-for-line (log text)
  "Waits up to 30 seconds for the card to write a line that holds the text."
  (loop repeat 300
        thereis (and (probe-file log) (search text (uiop:read-file-string log)))
        do (sleep 0.1)))

(defun stop-card (card)
  (uiop:terminate-process card)
  (uiop:wait-process card))

(defun ask-card-about (program capture)
  "Starts a card, sends it the capture and gives its answers, or nil when it failed."
  (let* ((port (+ 20000 (random 30000 (make-random-state t))))
         (log (concatenate 'string capture ".log"))
         (card (start-card program port log)))
    (unwind-protect
         (and (wait-for-line log "runs")
              (send-capture port (read-bytes capture)))
      (stop-card card))))

(defun replay-in-c (replay capture)
  (let ((output (concatenate 'string capture ".c")))
    (uiop:run-program (list replay capture) :output output)
    (read-bytes output)))

(defun judge-capture (program replay capture has-runts)
  "Gives a line for each way the answers differ from the model, and from C where C is safe."
  (let ((answers (ask-card-about program capture))
        (name (file-namestring capture))
        (failures '()))
    (unless (equalp answers (read-bytes (concatenate 'string capture ".expected")))
      (push (format nil "the card answers otherwise than the model on ~A" name) failures))

    (unless (or has-runts (equalp answers (replay-in-c replay capture)))
      (push (format nil "the card answers otherwise than C on ~A" name) failures))

    failures))

(defun make-wire-capture (work seed has-runts)
  (let ((capture (format nil "~A~D_~:[wire~;runts~].cap" work seed has-runts)))
    (if has-runts
        (make-capture seed *packets* capture "wire" "runts")
        (make-capture seed *packets* capture "wire"))
    capture))

(defun judge-card (work program replay seeds)
  (loop for seed below seeds
        append (loop for has-runts in '(nil t)
                     append (judge-capture program replay (make-wire-capture work seed has-runts)
                                           has-runts))))

(defun main (seeds)
  (let ((work (make-work-folder "market_card")))
    (unwind-protect
         (let* ((card (prepare-card work))
                (replay (build-c work "replay")))
           (uiop:wait-process (start-build card))

           (let ((failures (judge-card work (find-program card) replay seeds)))
             (format t "~D captures of a damaged feed sent to the card, each of up to ~D packets~%"
                     (* 2 seeds) *packets*)

             (dolist (failure failures)
               (format t "FAIL ~A~%" failure))

             (if failures
                 (uiop:quit 1)
                 (format t "every answer of the card holds the bytes of the model and of C~%"))))
      (remove-work-folder work))))

(main (if (second sb-ext:*posix-argv*) (parse-integer (second sb-ext:*posix-argv*)) 3))
