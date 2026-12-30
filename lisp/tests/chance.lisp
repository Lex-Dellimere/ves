;;;; Checks of the random numbers against lines that random.Random of Python 3.13 gave.

(in-package :ves-base-tests)

(defun print-hex (bytes)
  (format nil "~(~{~2,'0X~}~)" (coerce bytes 'list)))

(defun join-letters (letters)
  (coerce letters 'string))

(defun draw-numbers (chance)
  (append (list (round (* (draw-fraction chance) (expt 2 53))))
          (loop for count in '(0 1 31 32 33 64 100) collect (draw-bits chance count))
          (loop for limit in (list 1 2 1000 (expt 10 20)) collect (draw-below chance limit))
          (list (draw-range chance 5 50)
                (draw-range chance -10 10 3)
                (draw-range chance 10 -10 -3)
                (draw-inclusive chance 1 6))))

(defun draw-choices (chance)
  (let ((numbers (loop for number below 1000 collect number)))
    (list (print-hex (draw-bytes chance 7))
          (choose chance "abcdefgh")
          (join-letters (choose-many chance "abcdefgh" 5))
          (join-letters (choose-many chance "nqprbg" 9 '(8 8 4 1 1 2)))
          (join-letters (choose-many chance "xyz" 6 '(0.1d0 0.2d0 0.7d0)))
          (shuffle chance "abcdefghijkl")
          (join-letters (choose-some chance "abcdefgh" 3))
          (choose-some chance (subseq numbers 0 100) 4)
          (choose-some chance (subseq numbers 0 60) 10)
          (choose-some chance numbers 10))))

(defun draw-line (seed)
  "All kinds of draws for one seed, with the last behind more words than the generator keeps."
  (let ((chance (make-chance seed)))
    (format nil "~{~A ~}~{~A ~}~A"
            (draw-numbers chance)
            (loop for drawn in (draw-choices chance)
                  collect (if (consp drawn) (format nil "~{~A~^,~}" drawn) drawn))
            (loop repeat 700
                  for bits = (draw-bits chance 32)
                  finally (return bits)))))

(define-check "random numbers are those of Python"
  (loop for (seed line) on (split-lines (read-text (join-path (this-folder) "chance.txt")))
          by #'cddr
        do (demand-equal line
                         (draw-line (if (starts-with "text " seed)
                                        (subseq seed 5)
                                        (parse-integer (subseq seed 7)))))))

(define-check "a list keeps its order when it is shuffled into a new one"
  (let ((letters (list #\a #\b #\c #\d)))
    (shuffle (make-chance 1) letters)
    (demand-equal '(#\a #\b #\c #\d) letters)))
