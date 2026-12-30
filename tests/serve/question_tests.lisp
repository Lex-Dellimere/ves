;;;; Questions about a name: its type, its declaration, its uses and the selection around it.

(defpackage :question-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace :selections))

(in-package :question-tests)

(defparameter *sensor* "src/tools/sensor.ves")

(defmacro with-sensor ((workspace) &body body)
  "Binds the project sensor with both of its files open."
  `(with-workspace (,workspace (copy-project "sensor"))
     (open-file ,workspace)
     (open-file ,workspace :name *sensor*)
     ,@body))

(defun test-abilities-of-the-service ()
  (with-sensor (workspace)
    (let ((abilities (editor-abilities (workspace-editor workspace))))
      (dolist (name '("declarationProvider" "typeDefinitionProvider" "selectionRangeProvider"
                      "documentRangeFormattingProvider"))
        (read-field abilities name)))))

;;; Names

(defun find-type-of (workspace name mark)
  "The name of the type that the service goes to, or NIL."
  (let ((answer (ask-at workspace "typeDefinition" mark :name name)))
    (and answer
         (cut-range (shown-text workspace *sensor*) (read-field answer "range")))))

(defun test-type-of-a-name ()
  (with-sensor (workspace)
    (check-each (lambda (row)
                  (destructuring-bind (mark name wanted) row
                    (check-same "the type" (find-type-of workspace name mark) wanted)))
                `(("^kind = Sensor" ,*main* "Sort")
                  ("Sensor::^sort" ,*main* "Sort")
                  ("^hits +%" ,*main* nil)
                  ("^pair.first" ,*sensor* "Pair")
                  ("^Middle -> 2" ,*sensor* "Sort")
                  ("^Pair {" ,*sensor* "Pair")))))

(defun list-uses (workspace mark with-declaration)
  (ask-at workspace "references" mark
          :more (list "context" (make-json-object "includeDeclaration" with-declaration))))

(defun test-declaration-is-the-definition ()
  (with-sensor (workspace)
    (let ((definition (ask-at workspace "definition" "Sensor::^sort")))
      (check-that "there is a definition" definition)
      (check-same "the declaration" (ask-at workspace "declaration" "Sensor::^sort") definition))))

(defun test-uses-of-no-name ()
  (with-sensor (workspace)
    (check-same "uses where no name stands" (list-uses workspace "^    on start" t) nil)
    (check-same "uses of a name that nobody uses" (list-uses workspace "^limit" nil) #())))

;;; Selections

(defparameter *first-steps*
  '("value"
    "value, u8"
    "(value, u8)"
    "wrap(value, u8)"
    "out, wrap(value, u8)"
    "(out, wrap(value, u8))"
    "Linux::write(out, wrap(value, u8))"
    "High(value) -> Linux::write(out, wrap(value, u8))"))

(defparameter *steps-of-a-path* '("sort" "Sensor::sort" "Sensor::sort(reading)"))

(defun check-first-steps (shown wanted)
  (check-same "the first steps" (subseq shown 0 (min (length wanted) (length shown))) wanted))

(defun test-selection-grows-to-the-file ()
  (with-sensor (workspace)
    (let ((shown (list-selected-texts workspace *main* "^value, u8)")))
      (check-first-steps shown *first-steps*)
      (check-same "the last step" (first (last shown)) (shown-text workspace))
      (check-that "the reactor is a step"
                  (some (lambda (text) (starts-with "reactor Main {" text)) shown))
      (loop for (inner outer) on shown
            while outer
            do (check-that (format nil "~S holds ~S" outer inner)
                           (and (contains inner outer)
                                (string/= inner outer)))))

    (check-first-steps (list-selected-texts workspace *main* "Sensor::s^ort") *steps-of-a-path*)))

(defun test-selection-in-a-broken-text ()
  (with-sensor (workspace)
    (set-text (workspace-editor workspace)
              (locate workspace)
              (replace-once (shown-text workspace)
                            (format nil "Linux::exit(0)~%    }~%}")
                            "Linux::exit((0"))
    (check-first-steps (list-selected-texts workspace *main* "Sensor::s^ort") *steps-of-a-path*)))

(defun test-selection-in-an-empty-text ()
  (with-sensor (workspace)
    (set-text (workspace-editor workspace) (locate workspace) "")

    (let ((start (make-position 0 0)))
      (check-same "answers for two places"
                  (length (ask-file workspace "textDocument/selectionRange"
                                    :more (list "positions" (vector start start))))
                  2))))
