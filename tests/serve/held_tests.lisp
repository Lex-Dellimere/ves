;;;; Questions about a place that come while the check of the newest text is still at work.

(defpackage :held-tests
  (:use :cl :ves-base :ves-base/json :checks :processes :text-places :editor :workspace
        :stopped-checks))

(in-package :held-tests)

(defparameter *places*
  `((:changed . ,(make-position 7 19))
    (:elsewhere . ,(make-position 6 18))
    (:empty . ,(make-position 1 0)))
  "The changed line, a line that stays as it is, and a line with nothing in it.")

(defparameter *methods* '("hover" "definition" "documentHighlight"))

(defun ask-later-at (workspace method place)
  "The number of the request."
  (ask-later (workspace-editor workspace)
             (format nil "textDocument/~A" method)
             (add-fields (make-file-item (locate workspace))
                         "position" (cdr (assoc place *places*)))))

(defun ask-everything (workspace)
  "The number of each question, behind its place and its method."
  (loop for (place) in *places*
        append (loop for method in *methods*
                     collect (cons (list place method) (ask-later-at workspace method place)))))

(defun find-number (asked place method)
  (cdr (assoc (list place method) asked :test #'equal)))

(defun is-about-limit (answer)
  (and answer
       (contains "limit" (read-field answer "contents" "value"))))

(defun check-answers (workspace asked)
  (flet ((take (place method)
           (take-result (workspace-editor workspace) (find-number asked place method))))
    (check-that "hover in the changed line" (is-about-limit (take :changed "hover")))
    (check-same "the definition in the changed line"
                (read-field (take :changed "definition") "range" "start" "line")
                0)
    (check-same "marks in the changed line" (length (take :changed "documentHighlight")) 3)

    (dolist (method *methods*)
      (check-that (format nil "~A elsewhere" method) (take :elsewhere method)))

    (check-same "hover of an empty place" (take :empty "hover") nil)
    (check-same "the definition of an empty place" (take :empty "definition") nil)
    (check-same "marks of an empty place" (take :empty "documentHighlight") #())))

(defun change-and-ask-everything (workspace)
  "Sends the change and all questions in one write."
  (let ((editor (workspace-editor workspace)))
    (hold-messages editor)
    (set-text editor (locate workspace) *changed-halves*)

    (prog1 (ask-everything workspace)
      (release-messages editor))))

(defun test-questions-in-one-write-with-a-change ()
  (with-halves (workspace)
    (open-and-rest workspace)
    (check-answers workspace (change-and-ask-everything workspace))))

(defun test-answers-that-need-no-check ()
  "Those about lines that did not change come at once, and the others when the check has ended."
  (with-halves (workspace)
    (open-and-rest workspace)

    (let* ((asked (change-and-ask-everything workspace))
           (check (stop-check workspace)))
      (check-same "the answers before the check has ended"
                  (sort (gather-messages (workspace-editor workspace) 1) #'<)
                  (sort (loop for method in *methods*
                              collect (find-number asked :elsewhere method))
                        #'<))
      (continue-check check)
      (check-answers workspace asked))))

;;; One question that waits

(defun hold-question (workspace)
  "Changes the text, asks about the changed line and stops the check. Gives the number of the
question and the process of the check."
  (open-and-rest workspace)
  (hold-messages (workspace-editor workspace))
  (set-text (workspace-editor workspace) (locate workspace) *changed-halves*)

  (let ((number (ask-later-at workspace "hover" :changed)))
    (release-messages (workspace-editor workspace))

    (let ((check (stop-check workspace)))
      (check-waiting workspace number 0.3)

      (values number check))))

(defun check-waiting (workspace number seconds)
  (check-that "there is no answer yet"
              (not (member number (gather-messages (workspace-editor workspace) seconds)))))

(defun take-later (workspace number &key (seconds 20))
  (take-result (workspace-editor workspace) number :seconds seconds))

(defun test-check-that-fails ()
  (with-halves (workspace)
    (multiple-value-bind (number check) (hold-question workspace)
      (kill-check check)
      (check-same "hover" (take-later workspace number :seconds 5) nil)
      (check-that "the service tells of it"
                  (list-notes (editor-notices (workspace-editor workspace)) "window/logMessage")))))

(defun test-check-that-never-ends ()
  "The service ends it after a while, though other messages keep coming."
  (with-halves (workspace)
    (let ((number (hold-question workspace))
          (editor (workspace-editor workspace))
          (began (get-internal-real-time)))
      (flet ((count-seconds ()
               (/ (- (get-internal-real-time) began) internal-time-units-per-second)))
        (loop until (member number (gather-messages editor 0.3))
              do (check-that "the answer comes within 30 seconds" (< (count-seconds) 30))
                 (notify editor "$/setTrace" (make-json-object "value" "off")))

        (check-that "the check had 15 seconds" (> (count-seconds) 15)))

      (check-same "hover" (take-later workspace number) nil))))

(defun test-check-that-is-replaced ()
  (with-halves (workspace)
    (multiple-value-bind (number check) (hold-question workspace)
      (set-text (workspace-editor workspace)
                (locate workspace)
                (format nil "~A~%" *changed-halves*))
      (check-that "hover after another check" (is-about-limit (take-later workspace number)))
      (check-waiting workspace number 0.5)
      (check-same "the state of the replaced check" (read-state check) nil))))

(defun test-check-of-an-older-text ()
  "After several changes in a row the service lets a check end that is not of the newest text."
  (with-halves (workspace)
    (open-and-rest workspace)

    (let ((editor (workspace-editor workspace))
          (checks '()))
      (loop for value from 41 to 45
            do (set-text editor (locate workspace)
                         (replace-once *halves* "40" (princ-to-string value)))
               (push (stop-check workspace checks) checks))

      (set-text editor (locate workspace) *changed-halves*)

      (let ((number (ask-later-at workspace "hover" :changed)))
        (check-waiting workspace number 0.5)
        (check-same "the state of the fifth check" (first (read-state (first checks))) "T")
        (continue-check (first checks))
        (check-that "hover after the older check"
                    (is-about-limit (take-later workspace number)))))))

(defparameter *cancelled* -32800)
(defparameter *failed* -32803)

(defun test-question-that-is-cancelled ()
  (with-halves (workspace)
    (multiple-value-bind (number check) (hold-question workspace)
      (notify (workspace-editor workspace) "$/cancelRequest" (make-json-object "id" number))
      (check-same "the answer"
                  (read-field (take-later workspace number :seconds 5) "code")
                  *cancelled*)
      (continue-check check)
      (check-main workspace)
      (check-waiting workspace number 0))))

(defun check-end-of-service (workspace)
  (let ((editor (workspace-editor workspace)))
    (notify editor "exit" 'null)
    (check-that "the service ends"
                (await (lambda () (not (is-alive (editor-id editor)))) :seconds 5))
    (check-same "its exit code" (outcome-code (finish-program (editor-program editor))) 0)))

(defun test-end-while-questions-wait ()
  (with-halves (workspace :ends-well nil)
    (open-and-rest workspace)
    (set-text (workspace-editor workspace) (locate workspace) *changed-halves*)

    (let ((editor (workspace-editor workspace))
          (hover (ask-later-at workspace "hover" :changed))
          (definition (ask-later-at workspace "definition" :empty)))
      (let ((symbols (ask-later editor "textDocument/documentSymbol"
                                (make-file-item (locate workspace)))))
        (stop-check workspace)

        (let ((shutdown (ask-later editor "shutdown" 'null)))
          (check-same "hover" (take-later workspace hover :seconds 5) nil)
          (check-same "the definition" (take-later workspace definition :seconds 5) nil)
          (check-same "a question on the whole file"
                      (read-field (take-later workspace symbols :seconds 5) "code")
                      *failed*)
          (check-same "shutdown" (take-later workspace shutdown :seconds 5) nil))))

    (check-end-of-service workspace)))

(defun test-service-that-may-start-no-process ()
  "No check can run, and still each question gets an answer."
  (with-halves (workspace :front '("prlimit" "--nproc=1:1") :ends-well nil)
    (open-file workspace)
    (check-same "hover" (ask-at workspace "hover" "l^imit") nil)))
