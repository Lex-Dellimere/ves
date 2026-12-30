;;;; Reads the programs of the conformance page. Each chapter with blocks of code is one.

(defpackage :conformance
  (:use :cl)
  (:import-from :ves-base/texts #:replace-text #:split-lines #:split-words #:starts-with)
  (:export #:read-chapters))

(in-package :conformance)

(defun list-fenced-blocks (lines)
  "The texts between a line of three quotes and the next line that begins with them."
  (loop with block-lines = '()
        with is-inside = nil
        for line in lines
        when (and is-inside (starts-with "```" line))
          collect (format nil "~{~a~%~}" (reverse block-lines))
          and do (setf is-inside nil)
        else when is-inside
          do (push line block-lines)
        else when (string= line "```")
          do (setf is-inside t)
             (setf block-lines '())))

(defun find-line-starting (start text)
  (find-if (lambda (line) (starts-with start line)) (split-lines text)))

(defun is-path-letter (letter)
  (or (alphanumericp letter) (find letter "_:")))

(defun find-module-name (block)
  "The name in the first line that opens a module, or nothing."
  (let ((line (find-line-starting "module " block)))
    (when line
      (subseq line 7 (or (position-if-not #'is-path-letter line :start 7) (length line))))))

(defun starts-new-word (before letter)
  (and before
       (upper-case-p letter)
       (or (lower-case-p before) (digit-char-p before))))

(defun name-module-file (module-name)
  "Net::IPv4Frame stands in src/net/ipv4_frame.ves."
  (let ((words (with-output-to-string (stream)
                 (loop for before = nil then letter
                       for letter across module-name
                       do (when (starts-new-word before letter)
                            (write-char #\_ stream))
                          (write-char letter stream)))))
    (format nil "src/~a.ves" (string-downcase (replace-text words "::" "/")))))

(defun name-block-file (block)
  (let ((module-name (find-module-name block)))
    (cond
      ((find-line-starting "build: Project" block) "build.ves")
      (module-name (name-module-file module-name))
      (t "src/main.ves"))))

(defun split-chapters (lines)
  "Lists of lines, each from a line that begins with ### on."
  (loop with chapters = '()
        for line in lines
        do (cond
             ((starts-with "### " line) (push (list line) chapters))
             (chapters (push line (first chapters))))
        finally (return (mapcar #'reverse (reverse chapters)))))

(defun read-chapter (lines standard-build)
  "The name of a chapter and pairs of a path and a text, or nothing when it has no code."
  (let ((blocks (list-fenced-blocks lines)))
    (when blocks
      (cons (first (split-words (subseq (first lines) 4)))
            (cons (cons "build.ves" standard-build)
                  (loop for block in blocks
                        collect (cons (name-block-file block) block)))))))

(defun read-chapters (page)
  "All chapters with code. A path may come twice in one, and the last text counts."
  (let* ((lines (split-lines page))
         (standard-build (first (list-fenced-blocks lines))))
    (loop for chapter-lines in (split-chapters lines)
          for chapter = (read-chapter chapter-lines standard-build)
          when chapter
            collect chapter)))
