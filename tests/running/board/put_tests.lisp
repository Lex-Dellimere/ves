;;;; ves put, which writes a program to the drive of a board.

(defpackage :put-tests
  (:use :cl :ves-base :checks :parts :made-projects :drives :played-board :cases)
  (:shadowing-import-from :played-board #:show-drive))

(in-package :put-tests)

(defun test-put-on-a-mounted-drive ()
  (with-plain-board (board)
    (show-drive board)

    (let ((outcome (run-light "put" *light*)))
      (check-code outcome 0)
      (check-said outcome "The board took the program")
      (check-same "the output" (outcome-output outcome) "")
      (check-taken board (read-built-program)))))

(defun test-put-in-the-current-folder ()
  (with-plain-board (board)
    (show-drive board)
    (put-light board)))

(defun test-put-from-a-folder-inside ()
  (with-plain-board (board)
    (show-drive board)

    (let ((outcome (run-program (list (find-compiler) "put")
                                :folder (join-path *light* "src")
                                :seconds 60)))
      (check-code outcome 0)
      (check-taken board (read-built-program)))))

(defun test-put-on-a-place-with-a-space ()
  (with-plain-board (board)
    (show-drive board :place "media/my \\ board/RP2350")
    (put-light board)))

(defun test-put-on-a-drive-that-nobody-mounted ()
  (with-plain-board (board)
    (show-drive board :is-mounted nil)
    (put-light board)
    (check-same "the words for udisksctl"
                (read-text (join-path *work-folder* "asked"))
                (format nil "mount --no-user-interaction -b /dev/disk/by-label/RP2350~%"))))

(defun write-small-project ()
  "The same program for a Pico."
  (let ((build (read-build-file "Pico2" "Pico" "4MiB" "2MiB" "520KiB" "256KiB")))
    (setf *light* (write-project (read-source "hello") :build build))))

(defun test-put-on-a-pico ()
  (with-plain-board (board)
    (write-small-project)
    (apply #'show-drive board (list-small-options))
    (check-taken board nil)
    (put-light board)))

(defun test-put-on-the-pico-of-two-boards ()
  "The drive of a Pico 2 beside it is left alone."
  (with-plain-board (board)
    (write-small-project)
    (show-drive board :device "sdy")
    (apply #'show-drive board :place "media/small" (list-small-options))
    (put-light board)
    (check-same "what lies on the other drive"
                (list-files (drive-place (find-drive board "sdy")))
                '("INFO_UF2.TXT"))))

(defun test-put-while-a-program-runs ()
  (with-plain-board (board)
    (show-port board)

    (let ((outcome (put-light board)))
      (check-said outcome "by itself")
      (check-that "nobody has to hold the button"
                  (not (contains "Hold BOOTSEL" (outcome-errors outcome)))))

    (check-same "how often the port was closed at 1200 baud" (played-board-touch-count board) 1)))

(defun test-put-beside-a-mount-that-stayed ()
  "The place of a drive that has gone is still taken, so the drive comes to another one."
  (with-plain-board (board)
    (show-drive board :place "media/RP2350")

    (with-board-lock (board)
      (setf (drive-place (find-drive board)) (join-path *work-folder* "media/RP23501"))
      (mount-drive (find-drive board)))

    (check-said (put-light board) "/media/RP23501.")))

(defun test-put-once-the-button-is-held ()
  (with-plain-board (board)
    (with-command (command "put")
      (await-errors command "Hold BOOTSEL" :seconds 60)
      (show-drive board)
      (await-errors command "The board took the program" :seconds 60)
      (check-taken board (read-built-program)))))

(defun read-seconds ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defun test-put-with-no-board ()
  (with-plain-board (board)
    (let* ((start (read-seconds))
           (outcome (run-light "put"))
           (seconds (- (read-seconds) start)))
      (check-code outcome 1)
      (check-said outcome "Hold BOOTSEL" "No board came")
      (check-that (format nil "it waits a minute, here ~,1F s" seconds) (< 55 seconds 75)))))

(defun find-hello ()
  "A program that lies in the library."
  (project-path "boards/Pico2/hello.uf2"))

(defun test-put-a-file ()
  (with-plain-board (board)
    (show-drive board)
    (check-code (run-light "put" (find-hello)) 0)
    (check-taken board (read-bytes (find-hello)))))
