;;;; Whether a listing builds as the document says, and whether the messages are those it quotes.

(in-package :run-guide)

(defstruct listing
  block-of
  how)

(defstruct promise
  "A message that a document quotes."
  document
  number
  code
  text)

(defun describe-answer (said)
  (let ((found (find-matches "(?m)^(?:error|warning)\\[(V\\d+)\\]: (.*)\\nat (\\S+)" said)))
    (if found
        (format nil "~{~A~^ / ~}"
                (loop for (nil code words place) in found
                      repeat 4
                      collect (format nil "~A ~A ~A" code place (cut-text words 110))))
        (replace-text (cut-text (string-trim '(#\Space #\Newline) said) 200)
                      (string #\Newline)
                      " / "))))

(defun match-head (line)
  (find-match "\\A(?:error|warning)\\[(V\\d+)\\]: .*\\z" line))

(defun quotes-message (block-of)
  (or (starts-with "error[" (block-of-text block-of))
      (starts-with "warning[" (block-of-text block-of))))

(defun list-promises-of (block-of)
  (let* ((lines (split-all-lines (block-of-text block-of)))
         (heads (loop for line in lines
                      for place from 0
                      when (match-head line)
                        collect place)))
    (loop for (place next) on heads
          collect (make-promise
                   :document (block-of-document block-of)
                   :number (+ (block-of-number block-of) place)
                   :code (second (match-head (nth place lines)))
                   :text (trim-line-ends (join-lines (subseq lines place next)))))))

(defun is-nearer (one other listed)
  "Blocks of the same document come first, then the nearest, then the earlier."
  (flet ((rank (block-of)
           (list (if (string= (block-of-document block-of) (block-of-document listed)) 0 1)
                 (abs (- (block-of-number block-of) (block-of-number listed)))
                 (block-of-number block-of))))
    (loop for left in (rank one)
          for right in (rank other)
          when (/= left right)
            return (< left right))))

(defun find-nearby (listed source how)
  "The items of all the other listings, by name, those of the nearest first."
  (let ((nearby (make-hash-table :test 'equal))
        (with (or (find-setting how "with") "")))
    (dolist (other (stable-sort (copy-list source)
                                (lambda (one two)
                                  (is-nearer one two listed))))
      (loop for (name . part) in (list-items (block-of-text other))
            unless (gethash name nearby)
              do (setf (gethash name nearby) part)))

    (loop for (name) in (list-items (block-of-text listed))
          unless (contains name with)
            do (remhash name nearby))

    nearby))

(defun judge-stop (answer stop promises)
  "The listing has to stop with the message that a document quotes for this code."
  (let ((heads (loop for promise in promises
                     when (string= (promise-code promise) stop)
                       collect (first (split-all-lines (promise-text promise)))))
        (lines (split-all-lines (answer-said answer))))
    (unless (some (lambda (head)
                    (and (member head lines :test #'string=)
                         (not (and (starts-with "error" head) (eql (answer-code answer) 0)))))
                  heads)
      (format nil "must stop with ~{~A~^, ~}, gives ~A"
              heads (describe-answer (answer-said answer))))))

(defun judge-second-level (folder text nearby how)
  "A listing with also=CODE@LEVEL builds, and stops with that code at that level."
  (destructuring-bind (stop level) (split-text (find-setting how "also") "@")
    (let ((answer (build-listing folder text nearby how level)))
      (unless (and (/= (answer-code answer) 0)
                   (contains (format nil "error[~A]" stop) (answer-said answer)))
        (format nil "must stop with ~A at ~A, gives ~A"
                stop level (describe-answer (answer-said answer)))))))

(defun judge-listing (folder listing source promises)
  "NIL, or what is wrong with the listing."
  (let* ((block-of (listing-block-of listing))
         (text (block-of-text block-of))
         (how (listing-how listing))
         (nearby (find-nearby block-of source how))
         (answer (build-listing folder text nearby how (find-setting how "level")))
         (stop (find-setting how "stops")))
    (cond (stop (judge-stop answer stop promises))
          ((/= (answer-code answer) 0) (describe-answer (answer-said answer)))
          ((find-setting how "also") (judge-second-level folder text nearby how)))))

(defun ask-command (word place)
  "What the compiler says to a word, with the word itself struck out."
  (let ((outcome (run-program (list *compiler* word "project") :folder place :seconds 5)))
    (if (outcome-timed-out outcome)
        (format nil "~A waits for something" word)
        (replace-text (concatenate 'string (outcome-output outcome) (outcome-errors outcome))
                      word
                      "WORD"))))

(defun judge-commands (work text)
  "Every command that the block shows has to be one that the compiler knows."
  (let ((place (join-path work "commands")))
    (write-text (join-path place "project/build.ves") (make-build-file "LinuxX86_64" nil))
    (write-text (join-path place "project/src/main.ves") *ends*)
    (make-folder (join-path place "project/build"))

    (let* ((unknown (ask-command "zzz" place))
           (asked (remove-duplicates (mapcar #'second (find-matches "(?m)^ves (\\w+)" text))
                                     :test #'string=
                                     :from-end t))
           (lacking (remove-if-not (lambda (word)
                                     (string= (ask-command word place) unknown))
                                   asked)))
      (when lacking
        (format nil "the compiler has no command ~{~A~^, ~}" lacking)))))
