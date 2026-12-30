;;;; What the deadlines of many programs came to: the words, the refusals and the shares.

(defpackage :deadlines-summary
  (:use :cl :ves-base :deadlines-judging)
  (:import-from :ves-base/patterns #:replace-matches)
  (:export #:list-summary-lines #:is-too-thin))

(in-package :deadlines-summary)

(defparameter *kinds-of-marks*
  '((#\i . "inputs") (#\l . "interrupts") (#\t . "timers"))
  "What the first letter of a mark stands for.")

(defparameter *refusal* "error[V0427]")

(defparameter *most-printed* 5)

(defparameter *most-reasons* 8)

(defparameter *thin-words*
  "fewer than a quarter of the programs were measured, so this run says nothing")

(defun find-word (note)
  "The word of a judgement. A program without one stopped with a fault."
  (if note
      (judgement-what note)
      "broken"))

(defun count-texts (texts)
  "A cons of each text and how often it came, in the order in which they first came."
  (let ((counts '()))
    (dolist (text texts (reverse counts))
      (let ((entry (assoc text counts :test #'string=)))
        (if entry
            (incf (cdr entry))
            (push (cons text 1) counts))))))

(defun print-counts (notes)
  (let ((counts (sort (count-texts (mapcar #'find-word notes)) #'string< :key #'car)))
    (format nil "~{~a~^ ~}"
            (loop for (word . count) in counts
                  collect (format nil "~a ~d" word count)))))

(defun find-reason (why)
  "The fifth line from the refusal on, with the letter N for each number."
  (let* ((start (or (search *refusal* why) 0))
         (line (nth 4 (split-lines (subseq why start)))))
    (replace-matches "\\d+" (or line "") "N")))

(defun list-reason-lines (notes)
  (let* ((reasons (loop for note in notes
                        when (string= (find-word note) "refused")
                          collect (find-reason (judgement-why note))))
         (counts (stable-sort (count-texts reasons) #'> :key #'cdr)))
    (loop for (reason . count) in counts
          repeat *most-reasons*
          collect (format nil "  refused ~d: ~a" count (cut-text reason 150)))))

(defstruct share
  "How much of its bound one deadline took."
  part
  seed
  row)

(defun list-shares (notes)
  (loop for note in notes
        when note
          append (loop for row in (judgement-rows note)
                       collect (make-share :part (/ (coerce (row-measured row) 'double-float)
                                                    (row-bound row))
                                           :seed (judgement-seed note)
                                           :row row))))

(defun list-kind-lines (shares)
  "One line for timers, interrupts and inputs each."
  (loop for (letter . name) in *kinds-of-marks*
        for parts = (sort (loop for share in shares
                                when (char= (char (row-mark (share-row share)) 0) letter)
                                  collect (share-part share))
                          #'<)
        when parts
          collect (format nil "~a: ~d measured, share of the bound: middle ~,2f, most ~,2f"
                          name
                          (length parts)
                          (nth (floor (length parts) 2) parts)
                          (car (last parts)))))

(defun is-closer (one other)
  "Whether one share comes before another: by size, then by seed and name."
  (let ((one-row (share-row one))
        (other-row (share-row other)))
    (cond
      ((/= (share-part one) (share-part other)) (> (share-part one) (share-part other)))
      ((/= (share-seed one) (share-seed other)) (> (share-seed one) (share-seed other)))
      (t (and (string> (row-name one-row) (row-name other-row)) t)))))

(defun list-closest-lines (shares)
  (loop for share in (sort (copy-list shares) #'is-closer)
        for row = (share-row share)
        repeat *most-printed*
        collect (format nil "  ~,2f in ~d, ~a: ~d of ~d"
                        (share-part share)
                        (share-seed share)
                        (row-name row)
                        (row-measured row)
                        (row-bound row))))

(defun is-too-thin (notes)
  "Whether fewer than a quarter of the programs were measured, so that the run says nothing."
  (< (* 4 (count "same" notes :key #'find-word :test #'string=))
     (length notes)))

(defun list-summary-lines (notes)
  (let ((shares (list-shares notes)))
    (append (list (print-counts notes))
            (list-reason-lines notes)
            (list-kind-lines shares)
            (list-closest-lines shares)
            (when (is-too-thin notes)
              (list *thin-words*)))))
