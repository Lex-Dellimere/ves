;;;; Sizes, stack and times of functions, the code between, and the limits in a program.

(defpackage :figure-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace))

(in-package :figure-tests)

(defparameter *sensor* "src/tools/sensor.ves")

(defun list-names (figures)
  (read-fields (read-field figures "functions") "name"))

(defun check-figure (figure)
  (let ((name (read-field figure "name"))
        (stack (read-field figure "stack" "value")))
    (check-that (format nil "~A has bytes" name) (plusp (read-field figure "bytes" "value")))
    (check-that (format nil "the stack of ~A holds its frame" name)
                (>= stack (read-field figure "frame" "value")))
    (check-that (format nil "the stack of ~A is proven or checked" name)
                (member (read-field figure "stack" "mark") '("proven" "checked") :test #'string=))
    (check-same (format nil "the cycles of ~A are known" name)
                (read-field figure "cycles" "known")
                nil)))

(defun check-figures (workspace)
  (let ((figures (ask-file workspace "ves/figures" :name *sensor*)))
    (check-that "the figures are known" (read-field figures "known"))
    (check-same "functions that are missing"
                (set-difference '("sort" "level_of" "swap_pair" "total") (list-names figures)
                                :test #'string=)
                '())
    (map nil #'check-figure (read-field figures "functions"))))

(defun ask-at-level-of (workspace method &rest more)
  (request (workspace-editor workspace)
           method
           (apply #'add-fields (find-place workspace "^level_of(" *sensor*) more)))

(defun check-intermediate-code (workspace)
  (check-same "the size of one function"
              (list-names (ask-at-level-of workspace "ves/size"))
              '("level_of"))

  (let* ((code (ask-at-level-of workspace "ves/intermediate"))
         (lines (coerce (read-field code "lines") 'list))
         (first (read-field code "range" "start" "line"))
         (last (read-field code "range" "end" "line")))
    (check-that "five lines or more" (>= (length lines) 5))
    (check-that "one of them returns"
                (some (lambda (line) (contains "return" (read-field line "text"))) lines))
    (check-same "lines outside of the function"
                (remove-if (lambda (line)
                             (<= first (or (find-json line "line") first) last))
                           lines)
                '()))

  (let ((machine (ask-at-level-of workspace "ves/intermediate" "level" "machine")))
    (check-same "machine code is known" (read-field machine "known") nil)
    (check-that "the service says why" (find-json machine "reason"))))

(defun add-limits (text)
  "Two limits in the claims of level_of."
  (let ((claims (search "    } $ {" text :start2 (search "    level_of(" text)))
        (words "    } $ {"))
    (join-texts (list (subseq text 0 claims)
                      (format nil "~A~%        bytes 2~%        stack 4000" words)
                      (subseq text (+ claims (length words)))))))

(defun check-limits-of-figure (workspace)
  (set-text (workspace-editor workspace)
            (locate workspace *sensor*)
            (add-limits (shown-text workspace *sensor*)))

  (let ((figure (aref (read-field (ask-at-level-of workspace "ves/figures") "functions") 0)))
    (check-same "the limit of bytes" (read-field figure "bytes" "limit") 2)
    (check-same "the limit of the stack" (read-field figure "stack" "limit") 4000))

  (check-same "the message on the broken limit"
              (last (read-fields (list-shown workspace
                                             (editor-notices (workspace-editor workspace))
                                             *sensor*)
                                 "code"))
              '("V0425")))

(defun test-figures-of-functions ()
  (with-workspace (workspace (copy-project "sensor"))
    (let ((text (open-file workspace :name *sensor*)))
      (check-figures workspace)
      (check-intermediate-code workspace)
      (check-limits-of-figure workspace)

      (set-text (workspace-editor workspace)
                (locate workspace *sensor*)
                (replace-once text "0..99 -> Low" "0..99 -> Lo"))

      (let ((broken (ask-file workspace "ves/figures" :name *sensor*)))
        (check-same "figures of a project with errors" (read-field broken "known") nil)
        (check-that "the service says why" (find-json broken "reason"))))))

;;; The same messages about limits in an editor as from ves build

(defun make-deadline (time)
  (format nil "lit = not lit~%    } $ {~%        deadline ~A~%    }" time))

(defparameter *limits*
  `(("cycles 4000" "cycles 4000" ())
    ("cycles 4000" "cycles 1" ("V0420"))
    ("cycles 4000" "stack 4000" ())
    ("cycles 4000" "bytes 1" ("V0425"))
    (,(format nil "lit = not lit~%    }") ,(make-deadline "1ms") ())
    (,(format nil "lit = not lit~%    }") ,(make-deadline "1us") ("V0427")))
  "Words of the program, what comes in their place, and the messages on that.")

(defun list-codes-of-build (workspace)
  (loop for message in (read-messages
                        (outcome-errors (run-ves "build" (workspace-folder workspace))))
        when (string= (message-kind message) "error")
          collect (message-code message)))

(defun check-limit (workspace text old new codes)
  (let ((changed (replace-text text old new))
        (editor (workspace-editor workspace)))
    (setf (editor-notices editor) '())
    (set-text editor (locate workspace) changed)
    (check-that "the figures are known"
                (read-field (ask-file workspace "ves/figures") "known"))
    (check-same "the messages in the editor"
                (loop for params in (list-notes (editor-notices editor)
                                                "textDocument/publishDiagnostics")
                      append (read-fields (read-field params "diagnostics") "code"))
                codes)

    (write-file workspace changed)
    (check-same "the messages of the build" (list-codes-of-build workspace) codes)))

(defun test-limits-as-in-a-build ()
  (with-workspace (workspace (copy-project "limits"))
    (let ((text (open-file workspace)))
      (check-main workspace)
      (check-each (lambda (limit)
                    (apply #'check-limit workspace text limit))
                  *limits*
                  :name #'second))))
