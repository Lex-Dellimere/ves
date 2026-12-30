;;;; Records that name the type of their fields once.

(defpackage :shared-type-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace :offers :colours))

(in-package :shared-type-tests)

(defparameter *colour* (read-source "colour_record.ves"))

(defmacro with-colour ((workspace) &body body)
  "Binds a program with such a record."
  `(with-workspace (,workspace (make-files "build.ves" (read-source "build.ves") *main* *colour*))
     (open-file ,workspace)
     (check-main ,workspace)
     ,@body))

(defun test-field-has-the-type-of-its-record ()
  (with-colour (workspace)
    (loop for (mark text) in `((,(format nil "    gre^en~%") "green: u8")
                               ("colour.re^d +" "red: u8 ? 0..99")
                               ("colour.dep^th" "depth: u16"))
          do (check-parts (hover-text workspace mark) (format nil "~%~A~%" text)))))

(defun list-offers (workspace old new)
  "The label and the detail of what is offered at the ^ in the new words."
  (loop for offer in (ask-offers workspace (replace-once *colour* old new))
        collect (list (read-field offer "label") (or (find-json offer "detail") ""))))

(defun check-green (offers)
  (check-that "green is offered with its type"
              (member '("green" "green: u8") offers :test #'equal)))

(defun test-offers-of-such-fields ()
  (with-colour (workspace)
    (check-same-set "fields"
                    (list-offers workspace "green = 2, depth = 3 }" "^ }")
                    '(("green" "green: u8") ("depth" "depth: u16")))
    (check-green (list-offers workspace "colour.red +" "colour.^ +"))))

(defun test-offers-of-types-behind-of ()
  (with-colour (workspace)
    (let ((labels (mapcar #'first (list-offers workspace "record of u8" "record of ^"))))
      (check-same "types that are missing"
                  (set-difference '("u8" "Fault") labels :test #'string=)
                  '())
      (check-that "no function is offered" (not (member "wrap" labels :test #'string=))))))

(defparameter *block* (format nil "= u32 {~%    colour.red + colour.depth~%}"))

(defun test-offers-in-a-function-on-one-line ()
  (with-colour (workspace)
    (dolist (typed '("colour.^" "colour.red + colour.^" "wrap(colour.^"))
      (check-green (list-offers workspace *block* (format nil "= u32 -> ~A" typed))))

    (check-that "the parameter is offered"
                (assoc "colour" (list-offers workspace *block* "= u32 -> col^(") :test #'string=))))

(defun test-rename-of-such-a-field ()
  (with-colour (workspace)
    (let ((answer (ask-at workspace "rename" (format nil "    gre^en~%")
                          :more '("newName" "leaf"))))
      (check-same "the count of edits"
                  (loop for edits being the hash-values of (read-field answer "changes")
                        sum (length edits))
                  2))))

(defun test-colours-of-an-open-record ()
  "A record without its last brace keeps the colours of its fields."
  (with-colour (workspace)
    (show-text workspace (replace-once *colour*
                                       (format nil "    depth: u16~%}")
                                       "    depth: u16"))

    (let ((tokens (list-tokens workspace)))
      (dolist (word '("red" "green" "depth"))
        (check-same (format nil "the colour of ~A" word)
                    (token-kind (find word tokens :key #'token-word :test #'string=))
                    "property")))))
