;;;; Breaking a paragraph into lines, at spaces and behind the hyphens of words.

(in-package :library-reference)

(defparameter *chunk*
  (concatenate 'string
               " +"
               "|(?<=[\\w!\"'&.,?])-{2,}(?=\\w)"
               "|[^ ]+?(?:"
               "-(?:(?<=[^\\d\\W]{2}-)|(?<=[^\\d\\W]-[^\\d\\W]-))(?=[^\\d\\W]-?[^\\d\\W])"
               "|(?= |\\z)"
               "|(?<=[\\w!\"'&.,?])(?=-{2,}\\w))")
  "A word or a run of spaces. A long word may also be cut behind one of its hyphens.")

(defun is-space-chunk (chunk)
  (every (lambda (character) (char= character #\Space)) chunk))

(defun cut-long-chunk (chunk space)
  "The place to cut a chunk that is longer than a whole line."
  (let ((hyphen (and (> (length chunk) space)
                     (position #\- chunk :from-end t :end space))))
    (if (and hyphen
             (plusp hyphen)
             (notevery (lambda (character) (char= character #\-)) (subseq chunk 0 hyphen)))
        (1+ hyphen)
        space)))

(defun fill-text (text width)
  "The text in lines of at most this many characters."
  (let ((chunks (mapcar #'first (find-matches *chunk* text)))
        (lines nil))
    (loop while chunks
          do (let ((line nil)
                   (size 0))
               (when (and lines (is-space-chunk (first chunks)))
                 (pop chunks))

               (loop while (and chunks (<= (+ size (length (first chunks))) width))
                     do (incf size (length (first chunks)))
                        (push (pop chunks) line))

               (when (and chunks (> (length (first chunks)) width))
                 (let ((place (cut-long-chunk (first chunks) (- width size))))
                   (push (subseq (first chunks) 0 place) line)
                   (setf (first chunks) (subseq (first chunks) place))))

               (when (and line (is-space-chunk (first line)))
                 (pop line))

               (when line
                 (push (join-texts (reverse line)) lines))))

    (join-texts (reverse lines) (string #\Newline))))
