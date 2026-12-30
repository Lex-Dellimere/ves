;;;; ves debug on emulated boards and on the simulated Pico and Pico 2.

(defpackage :board-dialog-tests
  (:use :cl :ves-base :checks :dialog :made-projects :parts :processes :projects :sockets))

(in-package :board-dialog-tests)

;;; Steps

(defun check-steps-to-function (dialog)
  (check-parts (dialog-first dialog) "in Main on start" "point.x = 5")
  (check-says dialog "next" "Log::info(\"starts\")")
  (check-says dialog "names" "point: Point = Point { x = 5, y = -4 }")
  (check-says dialog "next" "in Main on every 100ms")
  (say dialog "stop item_at")
  (check-says dialog "go" "in item_at" "found = list[place]")
  (check-same "the calls" (list-calls dialog) '("item_at" "Main on every 100ms"))
  (check-says dialog "names" "list: [u32; ..8] = [1, 2, 3, 4]" "place: usize = 1"))

(defun check-steps-from-function (dialog)
  (check-says dialog "out" "value = item_at(list, place)")
  (check-says dialog "next" "big = square(value)")
  (check-says dialog "into" "in square")
  (check-says dialog "names" "value: u32 = 2")
  (check-says dialog "next" "in Main on every 100ms" "big = square(value)")
  (check-says dialog "next" "Log::info")
  (check-says dialog "names" "big: u32 = 4"))

(defun check-steps (dialog)
  "Gives what is told up to the fault."
  (check-steps-to-function dialog)
  (check-steps-from-function dialog)
  (say dialog "clear")

  (let ((told (check-says dialog "go" "Fault: an index was outside its list." "in item_at")))
    (check-says dialog "names" "place: usize = 4")
    (check-says dialog "next" "point.x = 5")
    (check-says dialog "go" "Fault:")

    told))

(defun board-test-board-dialog (board)
  (with-dialog (dialog "steps" (read-source "on_board") :board board)
    (check-parts (check-steps dialog) "value 2 4" "value 4 16")
    (check-says dialog "go" "The program ended with 1.")
    (check-end-code dialog 1)))

(defun pico-test-dialog (board)
  (with-pico-dialog (dialog "steps" (read-source "on_board") board)
    (check-steps dialog)
    (send-words dialog "go")
    (sleep 1)
    (interrupt (find-debugger dialog))
    (check-parts (read-told dialog) "No reaction")
    (check-parts (read-server-log dialog) "starts" "value 2 4" "value 4 16")
    (end-dialog dialog)))

;;; Numbers with a point in their registers

(defun check-floats-in-functions (dialog)
  (say dialog "stop shifted")
  (check-says dialog "go" "in shifted")
  (check-says dialog "names" "from: f32 = 1.5" "step: f32 = 0.125")
  (check-same "the calls" (list-calls dialog) '("shifted" "moved" "Main on every 10ms"))

  (check-says dialog "out" "near = shifted(from, half)")
  (check-says dialog "next" "far = shifted(near, step)")
  (check-says dialog "names"
              "from: f32 = 1.5"
              "step: f32 = 0.25"
              "half: f32 = 0.125"
              "near: f32 = 1.625"))

(defun pico-test-shows-floats (board)
  (with-pico-dialog (dialog "floats" (read-source "floats") board)
    (check-floats-in-functions dialog)

    (check-says dialog "go" "in shifted")
    (say dialog "clear")
    (check-says dialog "out" "far = shifted(near, step)")
    (say dialog "next")
    (check-says dialog "names" "far: f32 = 1.875")

    (check-says dialog "out" "reached = moved(start, 0.25, rounds)")
    (say dialog "next")
    (check-says dialog "names" "start: f32 = 1.5" "reached: f32 = 1.875")
    (end-dialog dialog)))

;;; An address that nothing answers

(defun make-hole (start)
  (format nil "hole: Region = Region { start = ~A, size = 4KiB }~%" start))

(defun check-crash (dialog)
  (check-says dialog "go"
              "Held: the program used an address that the processor can't reach"
              "in Main on start")
  (check-says dialog "names" "passes: u32 = 7")
  (end-dialog dialog))

(defun pico-test-holds-at-a-crash (board)
  (with-pico-dialog (dialog "crash"
                            (read-source "breaks" "NOWHERE" "0x6000_0010")
                            board
                            :hole (make-hole "0x6000_0000"))
    (check-crash dialog)))

(defun board-test-board-holds-at-a-crash (board)
  (destructuring-bind (start nowhere) (if (string= board "FeatherF405")
                                          '("0x6000_0000" "0x6000_0010")
                                          '("0x0000_0000" "0x0000_0010"))
    (with-dialog (dialog "crash"
                         (read-source "breaks" "NOWHERE" nowhere)
                         :board board
                         :hole (make-hole start))
      (check-crash dialog))))

;;; Memory of a transfer

(defun board-test-board-shows-a-buffer-of-a-transfer (board)
  (let ((buffers (read-source "buffers")))
    (with-dialog (dialog "buffers" buffers :board board)
      (set-stop dialog buffers "inner[1] = 9")
      (say dialog "go")
      (check-says dialog "show inner" "inner: Wave = [1, 2, 3, 4, 5, 6]")
      (check-says dialog "show inner[2]" "inner[2]: u8 = 3")
      (check-says dialog "up" "Main on every 10ms")
      (check-says dialog "show wave" "wave: Wave = [1, 2, 3, 4, 5, 6]")

      (say dialog "clear")
      (set-stop dialog buffers "Log::info")
      (say dialog "go")
      (check-says dialog "values" "wave_memory: Wave = [1, 9, 3, 4, 5, 6]")
      (check-says dialog "names" "wave: Wave = [1, 9, 3, 4, 5, 6]" "last: u8 = 3")
      (end-dialog dialog))))

;;; The server of a simulated board

(defun check-refused (words sentence)
  (let ((outcome (run-ves words)))
    (check-same "the exit code" (outcome-code outcome) 1)
    (check-parts (outcome-errors outcome) sentence)))

(defun test-pico-needs-a-server ()
  (let ((folder (make-project "no_server" (read-source "on_board") :board "Pico2")))
    (check-refused (list "debug" folder) "A board needs a server")
    (check-refused (list "debug" folder (join-path folder "none.sock"))
                   "No server answers there.")))

(defun test-pico-joins-a-port ()
  (let ((folder (make-project "port" (read-source "on_board") :board "Pico2")))
    (with-program (server (list-server-words (find-program-file folder) "0")
                          :input ""
                          :seconds 60)
      (let* ((port (first (last (split-words (read-output-line server :seconds 30)))))
             (outcome (run-ves (list "debug" folder (format nil "localhost:~A" port))
                               :input (format nil "next~%end~%"))))
        (check-same "the exit code" (outcome-code outcome) 0)
        (check-parts (outcome-errors outcome) "in Main on start" "Log::info(\"starts\")")
        (check-that "the server ends with its client"
                    (await (lambda () (not (is-alive (program-id server))))))))))

(defun start-from-shell (words path)
  "A shell starts the program, waits until somebody listens at the path, and ends. Gives the number
of the process."
  (let* ((script (format nil "~{'~A' ~}>&2 & echo $!; while [ ! -S '~A' ]; do sleep 0.05; done; ~
                              sleep 0.5"
                         words path))
         (outcome (run-program (list "setsid" "--wait" "sh" "-c" script) :seconds 60)))
    (parse-integer (outcome-output outcome) :junk-allowed t)))

(defun test-pico-server-ends-with-its-caller ()
  (let* ((path (join-path *work-folder* "alone.sock"))
         (server (start-from-shell (list-server-words "nothing" path) path))
         (has-ended (await (lambda () (not (is-alive server))) :seconds 5)))
    (unless has-ended
      (sb-posix:kill server sb-posix:sigkill))

    (check-that "the server ends with its caller" has-ended)))

(defun test-pico-tells-a-lost-server ()
  (with-pico-dialog (dialog "lost" (read-source "counts") "Pico2")
    (send-words dialog "go")
    (sleep 0.2)
    (kill-server dialog)
    (check-parts (read-told dialog) "went away")
    (check-end-code dialog 1)))
