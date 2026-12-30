;;;; Speaks with the SD card of QEMU through the driver, and keeps files on it.

(in-package :card-tests)

(defstruct card-size
  name
  kind
  cluster-blocks
  bytes)

(defparameter *card-sizes*
  (list (make-card-size :name "card of 32 MB that counts bytes"
                        :kind 16
                        :cluster-blocks 1
                        :bytes (ash 1 25))
        (make-card-size :name "card of 4 GB that counts blocks"
                        :kind 32
                        :cluster-blocks 8
                        :bytes (ash 1 32))))

(defparameter *driver-commands*
  (list "start 400000" "mount" "append 700 1 512 log.txt"
        "append 3000 2 512 a longer name.csv" "append 100 3 100 log.txt" "list "
        "read log.txt"))

(defun format-card (size folder)
  "Makes a card with an empty volume that leaves its last MB free."
  (let* ((kilobytes (floor (- (card-size-bytes size) (ash 1 20)) 1024))
         (volume (make-volume :kind (card-size-kind size)
                              :cluster-blocks (card-size-cluster-blocks size)
                              :kilobytes kilobytes))
         (path (make-empty-volume volume folder)))
    (resize-file path (card-size-bytes size))

    path))

(defun carry-bytes (program card)
  "Plays the wire until the program says a line. Gives the line and the count of bytes."
  (loop for line = (hear-line program)
        for is-selected = (starts-with "+" line)
        while (or is-selected (starts-with "-" line))
        count t into traded
        do (tell-line program (trade-byte card is-selected (parse-integer line :start 1)))
        finally (return (values line traded))))

(defun run-command (program card command)
  "Gives the lines that a command says, and the count of bytes on the wire."
  (tell-line program command)

  (let ((said '())
        (total 0))
    (loop
      (multiple-value-bind (line traded) (carry-bytes program card)
        (push line said)
        (incf total traded)

        (unless (starts-with "name " line)
          (return (values (reverse said) total)))))))

(defun talk-to-card (card folder)
  "Gives all commands to the program. Gives its lines and the count of bytes on the wire."
  (let ((empty (write-text (join-path folder "empty") ""))
        (all-said '())
        (total 0))
    (with-program (program (append (find-tool-words) (list empty)))
      (dolist (command *driver-commands*)
        (multiple-value-bind (said traded) (run-command program card command)
          (setf all-said (append all-said said))
          (incf total traded))))

    (values all-said total)))

(defun check-start (line size)
  (let ((wanted (format nil "start Finished ~a" (floor (card-size-bytes size) 512))))
    (unless (string= line wanted)
      (list line))))

(defun check-driver-lines (lines)
  "Every command ends well, and the list ends at its end."
  (loop for line in lines
        unless (or (starts-with "name " line)
                   (string= line "list : AtEnd")
                   (ends-with "Finished" line))
          collect line))

(defun make-driver-files ()
  (make-files (list (list "log.txt" (join-octets (list (make-content 1 700) (make-content 3 100))))
                    (list "a longer name.csv" (make-content 2 3000)))))

(defun check-card-files (path)
  (let ((tree (read-tree (read-bytes path))))
    (append (mapcar #'show-problem (tree-problems tree))
            (compare-files (tree-files tree) (make-driver-files)))))

(defun talk-through-qemu (path size folder)
  "Runs the commands with the card in QEMU. Gives the lines and the count of bytes on the wire."
  (with-program (qemu (list-qemu-words path) :join-errors t)
    (talk-to-card (make-card :program qemu :own-replies (list-own-replies size)) folder)))

(defun test-card (size)
  "Gives the name with the count of bytes, and the faults, for one size of card."
  (with-work-folder (folder)
    (let ((path (format-card size folder)))
      (multiple-value-bind (lines traded)
          (talk-through-qemu path (card-size-bytes size) folder)
        (list (format nil "QEMU's ~a, ~a bytes on the bus" (card-size-name size) traded)
              (append (check-start (first lines) size)
                      (check-driver-lines (rest lines))
                      (judge-image path folder)
                      (when (= (card-size-kind size) 16)
                        (check-card-files path))))))))

(defun test-driver (seed rounds)
  (declare (ignore seed rounds))

  (test-each #'test-card *card-sizes* #'card-size-name))
