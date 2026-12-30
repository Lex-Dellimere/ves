;;;; Keeps what the board has sent: its lines, the raw noise as bytes and the facts about it.

(require :base (merge-pathnames "base.lisp" *load-truename*))
(require :board-log (merge-pathnames "board_log.lisp" *load-truename*))

(defpackage :results
  (:use :cl :board-log)
  (:import-from :ves-base #:join-path #:write-text #:write-bytes)
  (:export #:keep-lines #:keep-noise #:keep-facts #:find-warmth))

(in-package :results)

(defconstant +group-bits+ 192)

(defun find-warmth (facts)
  "The degrees of the chip, by the formula of the data sheet of the RP2350 for its sensor."
  (let ((volts (/ (* (find-number "warmth" facts) 3.3d0) 4096)))
    (- 27 (/ (- volts 0.706d0) 0.001721d0))))

(defun keep-lines (lines folder)
  (write-text (join-path folder "log.txt") (format nil "~{~A~%~}" lines)))

(defun pack-words (words)
  "Four bytes for each word, the lowest first."
  (let ((bytes (make-array (* 4 (length words)) :element-type '(unsigned-byte 8))))
    (dotimes (index (length bytes) bytes)
      (multiple-value-bind (word place) (floor index 4)
        (setf (aref bytes index) (ldb (byte 8 (* 8 place)) (aref words word)))))))

(defun name-sample (sample)
  "nil for a sample that holds no noise."
  (let ((facts (sample-facts sample)))
    (cond ((string= (sample-kind sample) "stream")
           (format nil "noise_chain_~D_distance_~D.bin"
                   (find-number "chain" facts) (find-number "distance" facts)))
          ((string= (sample-kind sample) "restarts") "noise_restarts.bin"))))

(defun keep-noise (log folder)
  (dolist (sample (board-log-samples log))
    (let ((name (name-sample sample)))
      (when name
        (write-bytes (join-path folder name) (pack-words (sample-words sample)))))))

(defun describe-stream (sample hertz)
  (let* ((facts (sample-facts sample))
         (least (find-number "least" facts))
         (distance (find-number "distance" facts)))
    (format nil "chain ~D distance ~D: ~D groups of 192 bits, ~D to ~D cycles from one to the ~
                 next, so the unit counts at ~D MHz or a bit more"
            (find-number "chain" facts) distance (find-number "groups" facts) least
            (find-number "most" facts)
            (round (* hertz distance +group-bits+) (* least 1000000)))))

(defun keep-facts (log folder)
  "What a reader of the noise files has to know about them."
  (let* ((facts (board-log-facts log))
         (hertz (find-number "clock" facts)))
    (write-text (join-path folder "facts.txt")
                (format nil "system clock ~D Hz, chip 0x~(~8,'0x~), ~,1F degrees~%~
                             the first bit is the lowest bit of the first byte, and every check ~
                             was off~%~
                             restarts: 1,152 bits after each reset of the noise unit, and the ~
                             chip kept its power~%~
                             ~{~A~%~}"
                        hertz (find-number "chip" facts) (find-warmth facts)
                        (loop for sample in (board-log-samples log)
                              when (string= (sample-kind sample) "stream")
                                collect (describe-stream sample hertz))))))

(provide :results)
