;;;; What ves put leaves alone, and what it refuses to write.

(defpackage :refusal-tests
  (:use :cl :ves-base :checks :parts :made-projects :drives :played-board :cases)
  (:shadowing-import-from :played-board #:show-drive))

(in-package :refusal-tests)

;;; Boards that are not ours

(defun test-leave-a-program-of-others-alone ()
  (with-plain-board (board)
    (show-port board :maker "Raspberry Pi")

    (let ((outcome (run-light "put")))
      (check-code outcome 1)
      (check-said outcome "left alone"))

    (check-same "how often it was touched" (played-board-touch-count board) 0)))

(defun test-leave-other-ports-alone ()
  (with-plain-board (board)
    (show-port board :maker "Ves" :product "1001")
    (check-code (run-light "put") 1)
    (check-same "how often it was touched" (played-board-touch-count board) 0)))

(defun check-never-written (&rest options)
  "The options say what is wrong with the drive."
  (with-plain-board (board)
    (apply #'show-drive board options)
    (check-code (run-light "put") 1)
    (check-same "what lies on the drive"
                (list-files (drive-place (find-drive board)))
                '("INFO_UF2.TXT"))
    (check-taken board nil)))

(defun test-never-write-to-another-chip ()
  (check-never-written :info (replace-text *info* "RP2350" "RPI-RP2")))

(defun test-never-write-to-a-small-board ()
  (apply #'check-never-written (list-small-options)))

(defun test-leave-the-other-chip-alone ()
  "A Pico that runs a program of Ves is not asked for its loader by a program for a Pico 2."
  (with-plain-board (board)
    (show-port board :product "000a")
    (check-code (run-light "put") 1)
    (check-same "how often it was touched" (played-board-touch-count board) 0)))

(defun test-never-write-to-a-longer-name ()
  (check-never-written :info (replace-text *info* "Board-ID: RP2350" "Board-ID: RP2350X")))

(defun test-never-write-to-a-stick-with-a-copy ()
  (check-never-written :model "Cruzer Blade"))

(defun test-stop-at-two-drives ()
  (with-plain-board (board)
    (show-drive board)
    (show-drive board :device "sdy" :place "media/other")

    (let ((outcome (run-light "put")))
      (check-code outcome 1)
      (check-said outcome "Two boards"))

    (check-taken board nil)))

(defun test-say-that-the-drive-is-full ()
  (with-plain-board (board)
    (show-drive board :size "8k")

    (let ((outcome (run-light "put")))
      (check-code outcome 1)
      (check-said outcome "did not take the whole program"))))

;;; Files and projects

(defconstant +block-size+ 512)
(defconstant +family-place+ 28 "Where a block of UF2 names the chip.")
(defparameter *other-family* #(#x57 #x5A #x75 #x57) "The STM32F4.")

(defun change-family (bytes)
  "The same program for another chip."
  (let ((changed (copy-seq bytes)))
    (loop for place from +family-place+ below (length changed) by +block-size+
          do (replace changed *other-family* :start1 place))

    changed))

(defun make-wrong-files ()
  "Each as a name and its bytes."
  (let* ((good (read-bytes (project-path "boards/Pico2/hello.uf2")))
         (size (length good)))
    `(("cut" ,(subseq good 0 (- size 100)))
      ("short" ,(subseq good 0 (- size +block-size+)))
      ("chip" ,(change-family good))
      ("text" ,(encode-text (join-texts (loop repeat 200 collect "hello"))))
      ("empty" ,(encode-text "")))))

(defun check-refused-file (name bytes)
  (let ((path (join-path *work-folder* (format nil "~A.uf2" name))))
    (write-bytes path bytes)

    (let ((outcome (run-light "put" path)))
      (check-code outcome 1)
      (check-said outcome "is no program for the RP2350"))))

(defun test-refuse-a-file-for-two-chips ()
  "The first block is for the RP2350 and the last one for the RP2040."
  (with-plain-board (board)
    (show-drive board)

    (let* ((good (read-bytes (project-path "boards/Pico2/hello.uf2")))
           (place (+ (- (length good) +block-size+) +family-place+)))
      (check-refused-file "mixed" (replace good #(#x56 #xFF #x8B #xE4) :start1 place)))

    (check-taken board nil)))

(defun test-refuse-other-files ()
  (with-plain-board (board)
    (show-drive board)

    (loop for (name bytes) in (make-wrong-files)
          do (check-refused-file name bytes))

    (let ((outcome (run-light "put" (join-path *work-folder* "none.uf2"))))
      (check-code outcome 1)
      (check-said outcome "can't be read"))

    (check-taken board nil)))

(defparameter *program-of-linux*
  "reactor Main {
    on start {
        Linux::exit(0)
    }
}
")

(defun test-refuse-other-boards ()
  (with-plain-board (board)
    (show-drive board)
    (write-project *program-of-linux* :build (read-source "build_linux"))

    (let ((outcome (run-light "put")))
      (check-code outcome 1)
      (check-said outcome "This program is for LinuxX86_64"))

    (check-taken board nil)))

(defun test-refuse-a-broken-program ()
  "The program of an earlier build must not go to the board in its place."
  (with-plain-board (board)
    (show-drive board)
    (check-code (run-light "build" ".") 0)
    (write-project (read-source "hello" "+| 1" "+| one"))

    (let ((outcome (run-light "put")))
      (check-code outcome 1)
      (check-said outcome "error[V0201]"))

    (check-taken board nil)))
