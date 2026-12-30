;;;; What the service offers while a person writes.

(defpackage :writing-tests
  (:use :cl :ves-base :ves-base/json :checks :parts :text-places :editor :workspace :offers
        :fixes :test-programs)
  (:export #:with-ticker))

(in-package :writing-tests)

(defmacro with-program-of-tests ((workspace name) &body body)
  "Binds a copy of a project of other tests, with its program open."
  `(let ((folder (join-path *work-folder* "project")))
     (assemble-program ,name folder)

     (with-workspace (,workspace folder)
       (open-file ,workspace)
       (check-main ,workspace)
       ,@body)))

(defmacro with-ticker ((workspace) &body body)
  `(with-program-of-tests (,workspace "live/projects/ticker") ,@body))

(defparameter *line-in-reactor* 3)
(defparameter *line-in-reaction* 6)

(defun list-offered (workspace line words)
  (list-labels (ask-offers-on-line workspace line words)))

(defun check-offered (labels &rest wanted)
  (check-same "names that are missing" (set-difference wanted labels :test #'string=) '()))

;;; Names

(defun test-modules-are-offered ()
  (with-ticker (workspace)
    (flet ((list-behind (words)
             (list-offered workspace *line-in-reaction* (format nil "        ~A" words))))
      (check-offered (list-behind "Lo") "Log")
      (check-same "the functions of Log" (list-behind "Log::") '("info" "warn" "error"))
      (check-offered (list-behind "Bounded::") "append" "take_last")
      (check-offered (list-behind "Memory::") "read" "fill_after"))))

(defun test-each-name-is-offered-once ()
  (with-ticker (workspace)
    (let ((labels (list-offered workspace *line-in-reaction* "        co")))
      (check-same "places of count" (count "count" labels :test #'string=) 1)
      (check-same "the names without a second one"
                  (remove-duplicates labels :test #'string= :from-end t)
                  labels))))

(defun test-events-are-offered ()
  (with-ticker (workspace)
    (check-same-set "events"
                    (list-offered workspace *line-in-reactor* "    on ")
                    '("dma" "every" "input" "interrupt" "start"))))

(defun test-ports-are-offered ()
  (with-program-of-tests (workspace "programs/reactor_ports")
    (let ((line (position-if (lambda (row)
                               (starts-with "on input" (string-left-trim " " row)))
                             (split-rows (shown-text workspace)))))
      (check-same "the ports" (list-offered workspace line "    on input ") '("levels"))
      (check-offered (list-offered workspace line "    on ") "input levels"))))

(defun list-in-order (workspace line words)
  "The labels in the order in which an editor lists them."
  (list-labels (sort (ask-offers-on-line workspace line words)
                     #'string<
                     :key (lambda (offer) (read-field offer "sortText")))))

(defun test-what-a-line-starts-with-comes-first ()
  (with-ticker (workspace)
    (let ((labels (list-in-order workspace *line-in-reaction* "        ")))
      (check-same "the first words" (subseq labels 0 4) '("for" "ret" "var" "when"))
      (check-same-set "names behind them" (subseq labels 4 6) '("count" "out")))

    (check-same "the first words in a reactor"
                (subseq (list-in-order workspace *line-in-reactor* "    ") 0 3)
                '("ghost" "input" "on"))))

(defun test-every-beginning-of-a-program ()
  "The program is cut behind each word and sign, so that nothing stands after the place."
  (with-ticker (workspace)
    (let ((whole (shown-text workspace)))
      (loop for size from 1 below (length whole)
            for text = (subseq whole 0 size)
            unless (is-inside-word whole size)
              do (set-text (workspace-editor workspace) (locate workspace) text)
                 (ask-file workspace "textDocument/completion"
                           :more (list "position" (find-position text size))))

      (check-same "messages on the whole program"
                  (list-first-lines (show-text workspace whole))
                  '()))))

;;; A mistake in a name between braces

(defparameter *braced* (read-source "braced.ves"))

(defun check-fix-in-text (workspace given wrong wanted)
  "The fix covers the misspelt name alone, so the words around it stay."
  (let* ((text (replace-once *braced* "WORDS" given))
         (line (position-line (find-position text (search given text)))))
    (show-text workspace text)

    (let ((fix (find-if (lambda (action)
                          (nth-value 1 (find-json action "edit")))
                        (ask-fixes workspace
                                   (make-range (make-position line 0) (make-position line 60))))))
      (check-that "there is a fix" fix)

      (let ((edits (list-edits workspace fix)))
        (check-same "what it takes" (cut-range text (read-field edits 0 "range")) wrong)
        (check-same "the text after the fix"
                    (apply-edits text (subseq edits 0 1))
                    (replace-once *braced* "WORDS" wanted))))))

(defun test-name-in-braces-is-mended-alone ()
  (with-ticker (workspace)
    (check-fix-in-text workspace "hello {coun} there" "coun" "hello {count} there")
    (check-fix-in-text workspace
                       "é {count} of {pair.sped}"
                       "sped"
                       "é {count} of {pair.speed}")))
