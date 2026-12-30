;;;; Puts the code of each help into its program, and the program has to build then.
;;;; helps_as_code.cases holds the programs. "=== CODE NAME" starts one, and with ": PLACE; PLACE"
;;;; behind it that line says where the code of each help goes when its form does not tell. "for
;;;; BOARD" behind the name takes a board. A place is one of these:
;;;;   mark, text X                in place of the mark, or of a text
;;;;   line, line N                in place of a line and the block it opens
;;;;   before                      on a line before the mark
;;;;   rest                        in place of the marked line and all behind it in its block
;;;;   row, member                 as another last row, or another line of the reactor
;;;;   behind, top                 behind the function, or as an item at the top
;;;;   build                       in place of the same line of build.ves
;;;; and "without N" or "without N to M" behind it takes lines of the program away.

(load (merge-pathnames "../../lisp/load.lisp" *load-truename*))
(ves-loader:load-system "ves-base-texts/patterns")
(ves-loader:load-parts "small_projects" "helps/help_cases" "helps/help_messages"
                       "helps/code_lines" "helps/guesses" "helps/places")

(defpackage :helps-as-code
  (:use :cl :ves-base :ves-base/patterns :small-projects :help-cases :help-messages :guesses
        :places))

(in-package :helps-as-code)

(defparameter *most-helps* 2)

(defstruct answer
  "Faults say what is wrong with the helps of a case. Places holds a line for each help with code."
  (faults '())
  (places '()))

(defun check-project (settings program)
  "What the compiler says of it."
  (with-work-folder (folder)
    (write-project folder settings program)
    (outcome-errors (run-ves (list "check" folder) :seconds 60))))

(defun replace-setting (settings code)
  "Puts the code in place of the same field of build.ves."
  (let ((field (first (find-match "\\A\\w+" (first code)))))
    (replace-matches (format nil "(?m)^    ~A = .*\\n" field)
                     settings
                     (format nil "    ~A~%" (join-texts code (string #\Newline))))))

(defun check-help (case help place message)
  "NIL, or what is wrong with the program once the code of the help stands in it."
  (let* ((settings (write-settings case))
         (program (write-program case))
         (is-for-build (string= place "build"))
         (shown (if is-for-build
                    (replace-setting settings (help-code help))
                    (join-texts (put-code place
                                          (split-text program (string #\Newline))
                                          message
                                          (help-code help))
                                (string #\Newline))))
         (printed (if is-for-build
                      (check-project shown program)
                      (check-project settings shown))))
    (when (or (contains "error[" printed)
              (contains (format nil "[~A]" (help-case-code case)) printed))
      (format nil "~A~%~A~%does not build (~A): ~A"
              (help-line help) shown place (cut-text printed 400)))))

(defun choose-place (case message help number)
  "The place that the case names for the help with this number, or a guess."
  (let ((given (nth number (help-case-places case))))
    (if (member given '(nil "") :test #'equal)
        (guess-place (split-text (write-program case) (string #\Newline))
                     message
                     (help-code help))
        given)))

(defun check-helps (case message)
  (let* ((helps (list-helps (shown-message-notes message)))
         (answer (make-answer)))
    (when (notany #'help-code helps)
      (push (format nil "no help holds code: ~{~%~A~}" (shown-message-notes message))
            (answer-faults answer)))

    (when (> (length helps) *most-helps*)
      (push (format nil "there are ~D helps" (length helps)) (answer-faults answer)))

    (loop for help in (remove nil helps :key #'help-code)
          for number from 0
          for place = (choose-place case message help number)
          for fault = (check-help case help place message)
          do (push (format nil "~A  [~A]" (help-line help) place) (answer-places answer))
             (when fault
               (push fault (answer-faults answer))))

    answer))

(defun check-case (case)
  (let ((message (read-first-message (check-project (write-settings case) (write-program case)))))
    (if (and message (string= (shown-message-code message) (help-case-code case)))
        (check-helps case message)
        (make-answer :faults (list (format nil "the first error is ~A"
                                           (if message (shown-message-code message) "missing")))))))

(defun choose-cases (words)
  (remove-if-not (lambda (case)
                   (or (null words)
                       (some (lambda (word) (contains word (name-case case))) words)))
                 (read-cases)))

(defun count-answer (tally case answer shows-places)
  (if (answer-faults answer)
      (count-bad tally (format nil "~A: ~{~A~^~%~}"
                               (name-case case) (reverse (answer-faults answer))))
      (count-good tally))

  (when shows-places
    (print-line "~A~{~%    ~A~}" (name-case case) (reverse (answer-places answer)))))

(defun main (&key words places)
  (let* ((cases (choose-cases words))
         (answers (run-jobs #'check-case
                            cases
                            :on-fault (lambda (case fault)
                                        (declare (ignore case))
                                        (make-answer :faults (list (describe-fault fault))))))
         (tally (make-tally)))
    (loop for case in cases
          for answer in answers
          do (count-answer tally case answer places))

    (report-tally tally
                  (format nil "programs build with each of their ~D helps"
                          (loop for answer in answers
                                sum (length (answer-places answer)))))))

(run-driver #'main
            :about "Tests that the code in a help can be pasted. VES names the compiler."
            :options '(("--places" :flag nil "also print where the code of each help went"))
            :words "parts of codes and names of cases, or none for all")
