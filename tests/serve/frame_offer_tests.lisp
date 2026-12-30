;;;; Frames and units that the service offers, also in texts that end in the middle of a line.

(defpackage :frame-offer-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace :offers
        :frame-tests))

(in-package :frame-offer-tests)

(defun list-offered-above (workspace name mark words)
  "What is offered behind words that stand on a line of their own, above the one with the mark."
  (let* ((text (shown-text workspace name))
         (line (count-lines text (search mark text))))
    (check-same (format nil "places of ~S" mark) (count-places mark text) 1)
    (sort (list-labels (ask-offers-on-line workspace line words name)) #'string<)))

(defparameter *frames* '("body" "sensor" "world"))
(defparameter *units* '("metres" "seconds"))

(defparameter *offers-in-program*
  `(("x: vector3 in " ,@*frames*)
    ("x: vector3 in w" "world")
    ("x: vector3 of " ,@*units*)
    ("x: vector3 of metres per " ,@*units*)
    ("x: vector3 of metres per seconds in " ,@*frames*)
    ("x: Transform<" ,@*frames*)
    ("x: Transform<body, " ,@*frames*)
    ("x: Transform<body, s" "sensor")
    ("x: Maybe<Transform<body, " ,@*frames*)
    ("x: Turning::Reading<body, world, " ,@*units*)
    ("x = given as vector3 in " ,@*frames*)
    ("x = bits(given[0], fixed32 of " ,@*units*)
    ("for x in given, reduce n: vector3 in " ,@*frames*))
  "Words in a reaction, and all that is offered behind them.")

(defparameter *offers-in-function*
  '(("x: vector3 in " "From" "To" "body")
    ("x: vector3 of " "Amount" "seconds")
    ("x: Transform<To, " "From" "To" "body")
    ("x: Reading<From, To, " "Amount" "seconds")))

(defparameter *in-reaction* "level: Transform<body, world> =")
(defparameter *in-function* "gone: vector3 of Amount in From")

(defun list-in-reaction (workspace words)
  (list-offered-above workspace *main* *in-reaction* (format nil "        ~A" words)))

(defun list-in-function (workspace words)
  (list-offered-above workspace *turning* *in-function* (format nil "        ~A" words)))

(defun test-frames-and-units-are-offered ()
  (with-frames (workspace)
    (check-each (lambda (row)
                  (check-same "the offers" (list-in-reaction workspace (first row)) (rest row)))
                *offers-in-program*)))

(defun test-frames-are-offered-outside-of-functions ()
  (with-frames (workspace)
    (check-each (lambda (words)
                  (check-same "the offers"
                              (list-offered-above workspace *main* "mount: Transform<" words)
                              *frames*))
                '("flat(x: vector3 in " "k: Transform<" "k: vector3 of metres in ")
                :name #'identity)))

(defun test-frames-of-a-function-are-offered-in-it ()
  (with-frames (workspace)
    (check-each (lambda (row)
                  (check-same "the offers" (list-in-function workspace (first row)) (rest row)))
                *offers-in-function*)))

(defun check-offers (labels wanted unwanted)
  (check-same "names that are missing" (set-difference wanted labels :test #'string=) '())
  (check-same "names that are too many" (intersection unwanted labels :test #'string=) '()))

(defun test-other-places-offer-values-and-types ()
  (with-frames (workspace)
    (dolist (words '("for x in " "x: Transform<body, world> = " "x = level and " "seen("))
      (check-offers (list-in-reaction workspace words) '("mount" "flat") '()))

    (check-offers (list-in-reaction workspace "x: Maybe<") '("Transform") '("body"))
    (check-offers (list-in-function workspace "x = ") '("back") '("From"))))

;;; Parameters

(defun test-call-shows-its-frames ()
  (with-frames (workspace)
    (let* ((help (ask-at workspace "signatureHelp" "Transform::join(mount, ^attitude)"))
           (signature (read-field help "signatures" 0))
           (labels (read-fields (read-field signature "parameters") "label")))
      (check-same "the parameter at the place" (read-field help "activeParameter") 1)
      (check-same "the parameters"
                  labels
                  '("first: Transform<From, Middle>" "second: Transform<Middle, To>"))
      (apply #'check-parts (read-field signature "label") labels))))

(defun test-open-call-shows-its-units ()
  (with-frames (workspace)
    (show-text workspace (replace-once (shown-text workspace)
                                       "found = seen(given, level)"
                                       "found = seen(given, "))
    (check-parts (read-field (ask-at workspace "signatureHelp" "found = seen(given, ^")
                             "signatures" 0 "label")
                 "of metres per seconds in sensor")))

;;; Texts that end anywhere

(defparameter *quick-methods* '("completion" "signatureHelp"))
(defparameter *slow-methods* '("hover" "prepareRename" "documentHighlight"))

(defun ask-at-each-cut (workspace name words)
  "Cuts the file behind each word and sign from the words on, and asks at its end. The slow
questions, which wait for a check, come at every 25th cut."
  (loop with whole = (shown-text workspace name)
        with cuts = 0
        for size from (search words whole) below (length whole)
        for text = (subseq whole 0 size)
        unless (is-inside-word whole size)
          do (set-text (workspace-editor workspace) (locate workspace name) text)
             (incf cuts)

             (dolist (method (append *quick-methods*
                                     (and (zerop (mod cuts 25)) *slow-methods*)))
               (ask-file workspace
                         (format nil "textDocument/~A" method)
                         :name name
                         :more (list "position" (find-position text size))))
        finally (show-text workspace whole name)))

(defun check-service-still-answers (workspace)
  (check-that "the uses of a frame are known"
              (plusp (length (ask-at workspace "references" "frame ^world"
                                     :more (list "context"
                                                 (make-json-object "includeDeclaration" t)))))))

(defun test-every-beginning-of-a-program-with-frames ()
  (with-frames (workspace)
    (ask-at-each-cut workspace *main* "mount")
    (check-service-still-answers workspace)))

(defun test-every-beginning-of-a-module-with-frames ()
  (with-frames (workspace)
    (ask-at-each-cut workspace *turning* "    type Reading")
    (check-service-still-answers workspace)))
