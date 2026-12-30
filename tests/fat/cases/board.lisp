;;;; Runs the logger on the simulated Pico 2 with a card, through resets and losses of power.

(in-package :card-tests)

(defparameter *simulator* (project-path "tests/boards/simulator/run_pico2.lisp"))

(defparameter *logger* (project-path "examples/card_logger"))

(defparameter *writer-in-parts* (project-path "tests/fat/projects/in_parts"))

(defstruct outing
  name
  kind
  runs
  least-lines)

(defparameter *outings*
  (append
   (list (make-outing :name "FAT16, three seconds"
                      :kind 16
                      :runs '(("--milliseconds" "3200"))
                      :least-lines 3)
         (make-outing :name "FAT32, three seconds"
                      :kind 32
                      :runs '(("--milliseconds" "3200"))
                      :least-lines 3)
         (make-outing :name "FAT32, a reset of the board in the middle of a block"
                      :kind 32
                      :runs '(("--milliseconds" "3300" "--run-pin" "1009" "--resets" "1"))
                      :least-lines 2))
   (loop for cut in '(1 2 4 5 6 7)
         collect (make-outing
                  :name (format nil "FAT32, the power fails at write ~a of the card" cut)
                  :kind 32
                  :runs (list (list "--milliseconds" "3200" "--card-cut" (join-text cut))
                              (list "--milliseconds" "1200"))
                  :least-lines 1))))

(defun make-board-card (kind folder)
  (make-empty-volume (make-volume :kind kind :cluster-blocks 8 :kilobytes 65536) folder))

(defun simulate-board (project image words)
  "Runs a project on the simulated board with a card, and gives what it printed."
  (let ((program (join-path (find-build project) "build/program")))
    (outcome-output (run-program (list* "sbcl" "--script" *simulator* program "--card" image words)
                                 :join-errors t
                                 :seconds 900))))

(defun skip-digits (text place)
  "Gives the place behind the digits that begin at PLACE, or NIL when there is none."
  (let ((end (or (position-if-not #'digit-char-p text :start place) (length text))))
    (when (> end place)
      end)))

(defun skip-letter (text place letter)
  "Gives the place behind a letter, or NIL when another one stands there."
  (when (and place (< place (length text)) (char= (char text place) letter))
    (1+ place)))

(defun is-measurement (line)
  "Tells whether a line holds a time, a comma, and degrees with one digit behind the point."
  (let* ((number (skip-letter line (skip-digits line 0) #\,))
         (digits (when number (or (skip-letter line number #\-) number)))
         (point (when digits (skip-letter line (skip-digits line digits) #\.))))
    (and point
         (= (length line) (1+ point))
         (digit-char-p (char line point))
         t)))

(defun check-log (tree least-lines)
  "The file of the logger holds whole lines, and enough of them. Gives their count as well."
  (let* ((content (decode-text (or (find-file tree "temperature.csv") (make-octets 0))))
         (lines (split-text content (string #\Newline)))
         (is-whole (and (string= (first (last lines)) "")
                        (every #'is-measurement (butlast lines)))))
    (values (unless (and is-whole (>= (length (butlast lines)) least-lines))
              (list (format nil "the file holds ~s" content)))
            (length (butlast lines)))))

(defvar *card-lock* (sb-thread:make-mutex :name "a card in memory"))

(defun call-with-card (function image)
  "One card at a time lies in memory, since SBCL has room for few copies of 64 MB."
  (sb-thread:with-mutex (*card-lock*)
    (sb-ext:gc :full t)
    (funcall function (read-tree (read-bytes image)))))

(defun check-board-card (image least-lines folder)
  "Gives the faults on a card, and the count of lines that the logger wrote."
  (call-with-card
   (lambda (tree)
     (multiple-value-bind (faults count) (check-log tree least-lines)
       (values (append (mapcar #'show-problem (find-serious (tree-problems tree)))
                       faults
                       (when (null (tree-problems tree))
                         (judge-image image folder)))
               count)))
   image))

(defun check-end (printed)
  "A run ends when its time is over or when the power fails."
  (unless (or (contains "the time is over" printed) (contains "the power fails" printed))
    (list printed)))

(defun test-outing (outing)
  "Runs the logger as often as an outing asks for, on the same card."
  (with-work-folder (folder)
    (let* ((image (make-board-card (outing-kind outing) folder))
           (run-faults (loop for words in (outing-runs outing)
                             append (check-end (simulate-board *logger* image words)))))
      (multiple-value-bind (faults count)
          (check-board-card image (outing-least-lines outing) folder)
        (list (format nil "~a, ~a lines" (outing-name outing) count)
              (append run-faults faults))))))

(defun check-longest (printed)
  "Every reaction of the program takes less than a millisecond."
  (let* ((words "the longest took ")
         (place (search words printed))
         (longest (when place
                    (parse-integer printed
                                   :start (+ place (length words))
                                   :junk-allowed t))))
    (unless (and longest (< longest 1000))
      (list (join-text "a reaction takes too long: " printed)))))

(defun check-parts (tree printed)
  (let ((wanted (encode-text (format nil "40 bytes in each millisecond~%"))))
    (append (mapcar #'show-problem (tree-problems tree))
            (unless (is-same-content (find-file tree "written in parts.txt") wanted)
              (list (join-text "the file is not as written: " printed)))
            (check-longest printed))))

(defun test-parts ()
  "Writes a file in small parts, with a limit on the longest reaction. USB brings its line late."
  (with-work-folder (folder)
    (let* ((image (make-board-card 32 folder))
           (printed (simulate-board *writer-in-parts* image '("--milliseconds" "1500"))))
      (list "a file written in parts, 40 bytes each millisecond"
            (call-with-card (lambda (tree) (check-parts tree printed)) image)))))

(defun test-board (seed rounds)
  (declare (ignore seed rounds))

  (build-project *logger*)
  (build-project *writer-in-parts*)

  (test-each (lambda (outing) (if outing (test-outing outing) (test-parts)))
             (append *outings* (list nil))
             (lambda (outing) (if outing (outing-name outing) "a file written in parts"))))
