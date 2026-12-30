;;;; Builds the programs of these tests, finds places in them and gives the two keys.

(defpackage :secret-projects
  (:use :cl :ves-base :secret-boards)
  (:export #:*secrets-folder* #:list-keys #:build-folder #:build-for-board #:run-with-keys
           #:find-function #:find-function-at))

(in-package :secret-projects)

(defparameter *secrets-folder* (folder-of (this-folder)))

(defparameter *seconds-of-a-build* 60)

(defparameter *seed-line* "seed: u32 = 0x0000_0000")

(defparameter *key-size* 32)

(defun make-first-key ()
  (let ((key (make-array 64 :element-type '(unsigned-byte 8))))
    (dotimes (index 64 key)
      (setf (aref key index) (mod (+ (* index 73) 41) 256)))))

(defun turn-key (key)
  "A key that differs from the first in every byte."
  (let ((turned (copy-seq key)))
    (dotimes (index (length key) turned)
      (setf (aref turned index)
            (logxor (aref key index) (mod (+ #xA5 (* index 2)) 256))))))

(defun list-keys ()
  (let ((first-key (make-first-key)))
    (list first-key (turn-key first-key))))

(defun build-folder (compiler folder)
  "Builds the project and gives the path of its program."
  (let ((outcome (run-program (list compiler folder)
                              :seconds *seconds-of-a-build*
                              :stack :unlimited
                              :join-errors t))
        (program (join-path folder "build" "program")))
    (unless (and (has-succeeded outcome) (is-file program))
      (error "~a does not build: ~a" (base-name folder) (cut-text (outcome-output outcome) 600)))

    program))

(defun make-seed (key)
  "The first four bytes of the key as a number in which no half is 0. It has 31 bits, since a
larger one takes more instructions on RISC-V with 64 bits."
  (logior #x01010001
          (ldb (byte 31 0)
               (loop for index below 4
                     sum (ash (aref key index) (* 8 index))))))

(defun change-file (path &rest texts)
  "Puts new texts in the place of old ones, given in turns."
  (let ((text (read-text path)))
    (loop for (old-text new-text) on texts by #'cddr
          do (setf text (replace-text text old-text new-text)))

    (write-text path text)))

(defun aim-at-board (folder board)
  "Most projects are written for FeatherF405, some for QemuVirt. The memories of the RISC-V boards
have other places."
  (unless (eq board *feather*)
    (change-file (join-path folder "build.ves")
                 "board = FeatherF405," (format nil "board = ~a," (board-name board))
                 "board = QemuVirt," (format nil "board = ~a," (board-name board))
                 "0x0800_0000" "0x8000_0000"
                 "0x2000_0000" "0x8010_0000")))

(defun build-for-board (compiler project board folder key)
  "Builds a project of the folder boards, with the key as its seed where the source has one."
  (copy-folder (join-path *secrets-folder* "boards" project) folder)
  (aim-at-board folder board)
  (change-file (join-path folder "src" "main.ves")
               *seed-line* (format nil "seed: u32 = ~d" (make-seed key)))
  (build-folder compiler folder))

(defun run-with-keys (work &key with-first-again)
  "What the work gives for each key, side by side. It gets a folder of its own and the key."
  (destructuring-bind (first-key second-key) (list-keys)
    (with-work-folder (folder)
      (run-jobs (lambda (job)
                  (destructuring-bind (number key) job
                    (funcall work
                             (join-path folder (format nil "key~d" number))
                             (subseq key 0 *key-size*))))
                (loop for key in (if with-first-again
                                     (list first-key second-key first-key)
                                     (list first-key second-key))
                      for number from 0
                      collect (list number key))
                :jobs 3))))

(defparameter *place-of-the-processor* 18
  "Where an ELF file names its processor.")

(defparameter *arm-with-32-bits* 40)

(defun is-for-thumb (program)
  (= (aref (read-bytes program) *place-of-the-processor*) *arm-with-32-bits*))

(defun list-functions (program)
  "Pairs of a name and a place, the lowest place first. Thumb marks its functions with an odd place,
and the mark is dropped. On x86-64 a function may stand at an odd place."
  (loop with mark = (if (is-for-thumb program) 1 0)
        for line in (split-lines (outcome-output (run-program (list "nm" "-n" program))))
        for (place nil name) = (split-words line)
        when name
          collect (cons name (logandc2 (parse-integer place :radix 16) mark))))

(defun find-function (program name)
  (or (cdr (assoc name (list-functions program) :test #'string=))
      (error "~a has no function ~a" program name)))

(defun find-function-at (program place)
  "The name of the function in which the place lies."
  (car (find-if (lambda (row) (<= (cdr row) place))
                (list-functions program)
                :from-end t)))
