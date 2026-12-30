;;;; Works out expected.txt with words and exact numbers of Common Lisp.

(load (merge-pathnames "../../../lisp/load.lisp" *load-truename*))

(ves-loader:load-system "ves-base-texts/patterns")
(ves-loader:load-parts "../shared/expected" "numbers")

(defpackage :text-words
  (:use :cl :ves-base :ves-expected :word-numbers))

(in-package :text-words)

(defparameter *letters*
  (coerce (list #\Space #\Space #\Tab #\Return #\Newline
                #\a #\a #\b #\b #\0 #\1 #\2 #\7 #\- #\+ #\.)
          'string))

(defparameter *blanks* (list #\Space #\Tab #\Return #\Newline))

(defun draw-line (noise)
  (let ((letters (loop repeat (mod (draw-noise noise) 21)
                       collect (char *letters* (mod (draw-noise noise) 16)))))
    (coerce letters 'string)))

(defun split-blanks (line)
  "The words between spaces, tabs and line ends."
  (let ((words nil)
        (start nil))
    (loop for i from 0 to (length line)
          for is-blank = (or (= i (length line)) (member (char line i) *blanks*))
          do (cond ((not is-blank)
                    (setf start (or start i)))
                   (start
                    (push (subseq line start i) words)
                    (setf start nil))))

    (reverse words)))

(defun sum-word (total word)
  (setf total (mix-by-31 total (length word)))

  (loop for byte across (encode-text word)
        do (setf total (mix-by-31 total byte)))

  (mix-by-31 total (read-number-word word) (read-fixed-word word) (read-single-word word)))

(defun is-begun-with (words start-words)
  (equal (subseq words 0 (min (length start-words) (length words))) start-words))

(defun sum-pair (noise)
  "The sum of one line, how many of its words are numbers, and whether it begins as asked."
  (let* ((line (draw-line noise))
         (head (draw-line noise))
         (words (split-blanks line))
         (start (if (oddp (draw-noise noise)) (or (first words) "") head))
         (total (length words))
         (numbers 0))
    (dotimes (place 6)
      (let ((word (or (nth place words) "")))
        (setf total (sum-word total word))

        (when (is-long word)
          (incf numbers))))

    (let ((is-begun (is-begun-with words (split-blanks start))))
      (values (mix-by-31 total (if is-begun 1 2)) numbers (if is-begun 1 0)))))

(defun main ()
  (let ((noise (make-noise :state 11))
        (numbers 0)
        (begins 0)
        (lines nil))
    (dotimes (i 40)
      (let ((sum-of-all 0))
        (dotimes (j 50)
          (multiple-value-bind (sum found begun) (sum-pair noise)
            (incf numbers found)
            (incf begins begun)
            (setf sum-of-all (mix-by-31 sum-of-all sum))))

        (push (format nil "~D " sum-of-all) lines)))

    (write-expected (this-folder)
                    (append (reverse lines)
                            (list (format nil "~D ~D " numbers begins)
                                  "set speed 40 is a speed"
                                  "set speed 99999999 is no speed"
                                  "set is no speed"
                                  "stop")))

    0))

(run-driver #'main :about "Writes expected.txt of this program.")
