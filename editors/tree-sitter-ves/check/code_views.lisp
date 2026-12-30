;;;; Asks the compiler's own lexer and parser for the errors, words and nodes of files.

(defpackage :ves-editors/code-views
  (:use :cl :ves-base :ves-editors/listings)
  (:export #:list-errors #:map-views
           #:mistake #:mistake-code #:mistake-place #:mistake-line
           #:view-text #:view-tokens #:view-nodes
           #:token-kind #:token-start #:token-end
           #:code-node-kind #:code-node-number #:code-node-token #:code-node-last
           #:code-node-first #:code-node-second #:code-node-third #:code-node-value
           #:code-node-children #:find-node #:read-token))

(in-package :ves-editors/code-views)

(defparameter *most-letters* 600000
  "How many letters the reader gets at once, so that what it prints fits its memory.")

(defparameter *most-files* 1000)

(defstruct mistake
  "The first error in a file. place: counts letters from 0."
  code place line)

(defstruct token
  kind start end)

(defstruct code-node
  "A node of the compiler's tree. first, second, third and children are numbers of nodes, or 0."
  kind number token last first second third value children)

(defstruct view
  "What the compiler makes of one file. first-node: the number of the first node."
  text tokens nodes first-node)

(defun find-node (view number)
  "The node with this number, or NIL when the file has none."
  (let ((index (- number (view-first-node view))))
    (when (< -1 index (length (view-nodes view)))
      (svref (view-nodes view) index))))

(defun read-token (view place)
  "The text of the word at a place."
  (let ((token (svref (view-tokens view) place)))
    (decode-text (subseq (view-text view) (token-start token) (token-end token)))))

(defun split-batches (sizes)
  "Splits the files, given by their sizes in order, and gives how many each batch holds."
  (let ((batches '())
        (count 0)
        (letters 0))
    (dolist (size sizes)
      (when (and (plusp count)
                 (or (> (+ letters size) *most-letters*) (= count *most-files*)))
        (push count batches)
        (setf count 0)
        (setf letters 0))

      (incf count)
      (incf letters size))

    (reverse (if (plusp count) (cons count batches) batches))))

(defun print-listing (program paths folder is-short)
  "Runs the reader on some files and gives what it prints before the line END, as bytes.
is-short: errors alone."
  (with-work-folder (work :parent folder)
    (let ((names (join-path work "names.txt")))
      (write-text names (format nil "~{~A~%~}" paths))

      (let* ((words (append (list program names) (and is-short '("short"))))
             (outcome (run-program words :form :bytes :stack :unlimited))
             (listing (outcome-output outcome)))
        (unless (and (has-succeeded outcome) (is-listing-whole listing))
          (error "the reader stopped: ~A"
                 (cut-text (decode-text (outcome-errors outcome)) 2000)))

        (subseq listing 0 (- (length listing) 4))))))

(defun is-listing-whole (listing)
  "Whether it ends with the line END."
  (let ((size (length listing)))
    (and (>= size 4)
         (string= (decode-text (subseq listing (- size 4))) (format nil "END~%")))))

(defun starts-line-with (letter listing start)
  (and (< start (length listing))
       (= (aref listing start) (char-code letter))))

(defun parse-mistake (listing start)
  (multiple-value-bind (code place-start) (read-number listing (+ start 2))
    (multiple-value-bind (place line-start) (read-number listing place-start)
      (make-mistake :code code :place place :line (read-number listing line-start)))))

(defun read-file-errors (listing start)
  "The first error of the file whose listing starts here, and where the lines behind them start."
  (let ((place (1+ (find-line-end listing start)))
        (error nil))
    (loop while (starts-line-with #\E listing place)
          do (setf error (or error (parse-mistake listing place)))
             (setf place (1+ (find-line-end listing place))))

    (when (starts-line-with #\X listing place)
      (error "the reader can't open a file: ~A"
             (decode-text (subseq listing start (find-line-end listing start)))))

    (values error place)))

(defun read-all-errors (listing count)
  (let ((place 0))
    (loop repeat count
          collect (multiple-value-bind (error next) (read-file-errors listing place)
                    (setf place next)
                    error))))

(defun list-errors (program paths texts folder)
  "The first error of each file, NIL for one that the compiler reads whole.
texts: the bytes of the files. folder: takes a list of names for a moment."
  (let ((rest paths))
    (loop for count in (split-batches (mapcar #'length texts))
          for listing = (print-listing program (subseq rest 0 count) folder t)
          append (read-all-errors listing count)
          do (setf rest (nthcdr count rest)))))

(defun read-word (names listing start)
  "The word that starts here, and the place behind the space that ends it."
  (let ((end (position 32 listing :start start)))
    (values (read-name names listing start end) (1+ end))))

(defun parse-token (names listing start)
  (multiple-value-bind (kind number-start) (read-word names listing (+ start 2))
    (multiple-value-bind (token-start count-start) (read-number listing number-start)
      (make-token :kind kind
                  :start token-start
                  :end (+ token-start (read-number listing count-start))))))

(defun read-numbers (listing start end)
  (loop while (< start end)
        collect (multiple-value-bind (number next) (read-number listing start)
                  (setf start next)
                  number)))

(defun parse-code-node (names listing start end)
  (multiple-value-bind (kind number-start) (read-word names listing (+ start 2))
    (destructuring-bind (number token last first second third value &rest children)
        (read-numbers listing number-start end)
      (make-code-node :kind kind
                      :number number
                      :token token
                      :last last
                      :first first
                      :second second
                      :third third
                      :value value
                      :children children))))

(defun read-view (names listing text start)
  "The words and nodes of one file, and where the listing of the next one starts."
  (let ((tokens '())
        (nodes '()))
    (loop while (< start (length listing))
          for end = (find-line-end listing start)
          do (case (code-char (aref listing start))
               (#\T (push (parse-token names listing start) tokens))
               (#\N (push (parse-code-node names listing start end) nodes))
               (otherwise (loop-finish)))

             (setf start (1+ end)))

    (values (make-view :text text
                       :tokens (coerce (nreverse tokens) 'vector)
                       :first-node (if nodes (code-node-number (first (last nodes))) 0)
                       :nodes (coerce (nreverse nodes) 'vector))
            start)))

(defun map-batch (function listing files texts)
  (let ((names (make-names))
        (place 0))
    (loop for file in files
          for text in texts
          do (setf place (nth-value 1 (read-file-errors listing place)))
             (multiple-value-bind (view next) (read-view names listing text place)
               (setf place next)
               (funcall function file view)))))

(defun map-views (function program files folder &key find-path find-text)
  "Calls the function with each file and what the compiler makes of it.
find-path, find-text: give the path and the bytes of a file."
  (let ((rest files))
    (dolist (count (split-batches (mapcar #'length (mapcar find-text files))))
      (let ((batch (subseq rest 0 count)))
        (map-batch function
                   (print-listing program (mapcar find-path batch) folder nil)
                   batch
                   (mapcar find-text batch))
        (setf rest (nthcdr count rest))))))
