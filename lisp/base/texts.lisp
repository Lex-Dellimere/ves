;;;; Texts: from and to bytes, cut into pieces, searched and compared.

(defpackage :ves-base/texts
  (:use :cl :ves-base/buckets)
  (:export #:decode-text #:encode-text #:split-text #:split-lines #:split-words #:join-texts
           #:starts-with #:ends-with #:contains #:count-places #:replace-text
           #:replace-once #:cut-text #:cut-ending #:describe-difference))

(in-package :ves-base/texts)

(defun decode-text (bytes)
  "Bytes that are no UTF-8 become the character U+FFFD."
  (let ((simple (coerce bytes 'bytes)))
    (decode-part simple 0 (length simple))))

(defun encode-text (text)
  (coerce (sb-ext:string-to-octets text :external-format :utf-8) 'bytes))

(defun split-text (text separator)
  "The pieces between all places of the separator, empty ones too."
  (loop with size = (length separator)
        for start = 0 then (+ place size)
        for place = (search separator text :start2 start)
        collect (subseq text start place)
        while place))

(defun split-lines (text)
  "The lines without their ends."
  (loop with end = (length text)
        for start = 0 then (1+ place)
        while (< start end)
        for place = (or (position #\Newline text :start start) end)
        collect (subseq text start place)))

(defun is-space (character)
  (member character '(#\Space #\Tab #\Newline #\Return)))

(defun split-words (text)
  (loop for start = (position-if-not #'is-space text)
          then (position-if-not #'is-space text :start end)
        while start
        for end = (or (position-if #'is-space text :start start) (length text))
        collect (subseq text start end)))

(defun join-texts (texts &optional (separator ""))
  (with-output-to-string (joined)
    (loop for (text . rest) on texts
          do (write-string text joined)
             (when rest
               (write-string separator joined)))))

(defun starts-with (part text)
  (let ((size (length part)))
    (and (<= size (length text))
         (string= part text :end2 size))))

(defun ends-with (part text)
  (let ((start (- (length text) (length part))))
    (and (>= start 0)
         (string= part text :start2 start))))

(defun contains (part text)
  (and (search part text) t))

(defun count-places (part text)
  "How often the part stands in the text. Places do not overlap."
  (1- (length (split-text text part))))

(defun replace-text (text old new)
  "The text with the new part at every place of the old one."
  (join-texts (split-text text old) new))

(defun replace-once (text old new)
  "The text with the new part in place of the old one. A fault unless that stands there just once."
  (let ((count (count-places old text)))
    (unless (= count 1)
      (error "~S stands at ~D places, and one is needed" (cut-text old 80) count))

    (replace-text text old new)))

(defun cut-text (text most)
  "The first characters of the text, at most so many."
  (subseq text 0 (min most (length text))))

(defun cut-ending (ending text)
  "The text without the ending, if it has it."
  (if (ends-with ending text)
      (subseq text 0 (- (length text) (length ending)))
      text))

(defun describe-difference (wanted got)
  "One line on the first line that differs, or NIL for equal texts."
  (unless (string= wanted got)
    (loop for (wanted-line . wanted-rest) on (split-text wanted (string #\Newline))
          for (got-line . got-rest) on (split-text got (string #\Newline))
          for number from 1
          unless (and (string= wanted-line got-line) (eq (null wanted-rest) (null got-rest)))
            return (format nil "line ~D is ~S, wanted ~S" number got-line wanted-line))))
