;;;; Runs firmware on emulated boards and compares its log.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :builds (merge-pathnames "builds.lisp" *load-truename*))

(defpackage :boards
  (:use :cl :ves-base :builds)
  (:import-from :ves-base/patterns #:find-match)
  (:export #:build-firmware #:find-board #:find-machine #:find-flash #:is-as-wanted #:run-image))

(in-package :boards)

(defconstant +longest+ 30
  "The seconds that a log may take.")

(defconstant +pause+ 1/5)

(defparameter *arm*
  '("qemu-system-arm" "-M" "netduinoplus2" "-nographic"
    "-semihosting-config" "enable=on,target=native" "-kernel"))

(defparameter *riscv* '("-M" "virt" "-bios" "none" "-nographic" "-kernel"))

(defparameter *simulator*
  `("sbcl" "--script" ,(project-path "tests/boards/simulator/run_pico2.lisp")))

(defparameter *machines*
  `(("FeatherF405" . ,*arm*)
    ("QemuVirt" "qemu-system-riscv32" ,@*riscv*)
    ("QemuVirt64" "qemu-system-riscv64" ,@*riscv*)
    ("Pico2" . ,*simulator*)))

(defun find-machine (board)
  "The words in front of an image for the board."
  (or (cdr (assoc board *machines* :test #'string=))
      (error "no machine stands in for the board ~A" board)))

(defun find-board (folder)
  "The board that the project file of a folder names."
  (second (find-match "board = (\\w+)" (read-text (join-path folder "build.ves")))))

(defun build-firmware (source folder &rest except)
  "Copies a project into an empty folder and builds it. Gives the program, or nil, and the
messages. Names that match a pattern in except stay behind."
  (make-empty-folder folder)
  (copy-folder source folder :except (cons "build" except))
  (make-folder (join-path folder "build"))
  (compile-folder folder))

(defun find-flash (program)
  "The bytes that an image puts into flash: code, constants and the first values of memory."
  (let ((listed (run-program (list "arm-none-eabi-readelf" "-lW" program))))
    (loop for line in (split-lines (outcome-output listed))
          for words = (split-words line)
          when (equal (first words) "LOAD")
            sum (parse-integer (fifth words) :start 2 :radix 16))))

(defun is-line-as-wanted (row line)
  "A wanted line that ends in ... stands for all that start so."
  (if (ends-with "..." line)
      (starts-with (cut-ending "..." line) row)
      (string= row line)))

(defun is-as-wanted (printed wanted)
  "Whether the log starts with the wanted lines."
  (loop with rows = (split-lines printed)
        for line in (split-lines wanted)
        always (is-line-as-wanted (or (pop rows) "") line)))

(defun prepare-simulator ()
  "The first start compiles the simulator, which can take longer than a log may."
  (let ((outcome (run-program (list "sbcl" "--script"
                                    (project-path "tests/boards/simulator/prepare.lisp"))
                              :join-errors t)))
    (unless (has-succeeded outcome)
      (error "the simulator of the Pico 2 does not load:~%~A" (outcome-output outcome)))))

(defun read-log (words wanted)
  "Runs a machine until its log is as wanted, or for the longest time. Gives the log."
  (let ((ends (+ (get-internal-real-time) (* +longest+ internal-time-units-per-second)))
        (log ""))
    (with-program (running words :join-errors t)
      (close-input running)

      (loop until (or (is-as-wanted log wanted) (>= (get-internal-real-time) ends))
            for piece = (read-output-piece running :seconds +pause+)
            while piece
            do (setf log (concatenate 'string log (decode-text piece)))))

    log))

(defun run-image (program wanted &key (machine *arm*) more)
  "The log of an image on a machine, with more words behind the image."
  (when (equal machine *simulator*)
    (prepare-simulator))

  (read-log (append machine (list program) more) wanted))

(provide :boards)
