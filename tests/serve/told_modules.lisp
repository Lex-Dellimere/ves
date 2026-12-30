;;;; A program with two modules, of which some are broken, and what the service still answers.

(defpackage :told-modules
  (:use :cl :ves-base :ves-base/json :checks :parts :text-places :editor :workspace)
  (:export #:*sensor* #:*second* #:*sensor-text* #:*second-text* #:*main-text*
           #:*own-places* #:*second-places* #:*all-places* #:*name-places* #:*every-place*
           #:told #:told-workspace #:told-messages #:list-told-on #:list-texts
           #:with-told #:put-texts #:with-good-answers #:check-broken))

(in-package :told-modules)

(defparameter *sensor* "src/tools/sensor.ves")
(defparameter *second* "src/tools/second.ves")

(defparameter *sensor-text* (read-source "header_sensor.ves"))
(defparameter *second-text* (read-source "header_second.ves"))
(defparameter *main-text* (read-source "header_main.ves"))

(defun list-texts ()
  "Each file with its right text."
  `((,*main* . ,*main-text*) (,*sensor* . ,*sensor-text*) (,*second* . ,*second-text*)))

;;; Places at which names stand

(defparameter *own-places* `((,*main* "begin)") (,*main* "level(Sensor"))
  "Names that the program declares.")

(defparameter *second-places* `(,@*own-places* (,*main* "twin("))
  "Those and the name of the second module.")

(defparameter *all-places*
  `(,@*second-places* (,*main* "capped(") (,*main* "sort(") (,*main* "Sort)")
    (,*second* "capped("))
  "All names that are used outside of the sensor.")

(defparameter *name-places* (remove "Sort)" *all-places* :key #'second :test #'string=))

(defparameter *every-place*
  `(,@*all-places* (,*sensor* "limit:") (,*sensor* "sort(") (,*sensor* "capped(")
    (,*sensor* "Sort:")))

;;; The project

(defstruct told
  "A project in an editor, and the messages that each file got last: a line and a sentence each."
  workspace
  (messages (make-hash-table :test 'equal)))

(defun list-told-on (told name)
  (gethash name (told-messages told)))

(defun note-messages (told notices)
  (let ((workspace (told-workspace told)))
    (dolist (params (list-notes notices "textDocument/publishDiagnostics"))
      (loop for (name) in (list-texts)
            when (string= (read-field params "uri") (make-uri (locate workspace name)))
              do (setf (gethash name (told-messages told))
                       (loop for message across (read-field params "diagnostics")
                             collect (list (read-field message "range" "start" "line")
                                           (first (split-lines
                                                   (read-field message "message"))))))))))

(defun put-texts (told texts)
  "Changes some files in the editor, and waits for the messages."
  (let ((workspace (told-workspace told)))
    (loop for (name . text) in texts
          do (set-text (workspace-editor workspace) (locate workspace name) text))

    (note-messages told (check-main workspace))))

(defun make-module-project (folder-name)
  "Writes the right texts to the disk. Gives the folder."
  (let ((folder (join-path *work-folder* folder-name)))
    (write-text (join-path folder "build.ves") (read-source "build.ves"))

    (loop for (name . text) in (list-texts)
          do (write-text (join-path folder name) text))

    folder))

(defun find-text (name texts)
  (cdr (or (assoc name texts :test #'string=)
           (assoc name (list-texts) :test #'string=))))

(defun open-modules (workspace texts)
  "Opens the files with these texts first, and then the others."
  (let ((told (make-told :workspace workspace)))
    (dolist (name (remove-duplicates (mapcar #'first (append texts (list-texts)))
                                     :test #'string= :from-end t))
      (open-file workspace :name name :text (find-text name texts)))

    (note-messages told (check-main workspace))

    told))

(defmacro with-told ((told folder-name texts) &body body)
  "Binds a project whose files are open. Texts holds those that differ from the right ones."
  `(with-workspace (workspace (make-module-project ,folder-name) :editor (:ends-well nil))
     (let ((,told (open-modules workspace ,texts)))
       ,@body)))

;;; Answers

(defun list-answers (told places)
  "Whether a name may be renamed and what is said of it, for each place."
  (loop for (name words) in places
        append (loop for method in '("prepareRename" "hover")
                     collect (list (format nil "~A at ~A in ~A" method words name)
                                   (ask-at (told-workspace told) method (format nil "^~A" words)
                                           :name name)))))

(defun check-answers (told places good)
  (loop for (title answer) in (list-answers told places)
        do (check-same title answer (second (assoc title good :test #'string=)))))

(defun has-answer (row)
  (let ((answer (second row)))
    (and answer
         (not (nth-value 1 (find-json answer "message"))))))

(defmacro with-good-answers ((told good) &body body)
  "Binds a project with the right texts, and its answers for every place."
  `(with-told (,told "kept" '())
     (let ((,good (list-answers ,told *every-place*)))
       (check-same "places without an answer in the right text" (remove-if #'has-answer ,good) '())
       ,@body)))

(defun check-messages (told broken lines)
  "Each line has a message, and only broken files have any."
  (loop for (name line) in lines
        for messages = (list-told-on told name)
        do (check-that (format nil "line ~D of ~A has a message: ~A" line name messages)
                       (find line messages :key #'first)))

  (loop for (name) in (list-texts)
        unless (assoc name broken :test #'string=)
          do (check-same (format nil "messages on ~A" name) (list-told-on told name) '())))

(defun check-right-again (told broken good)
  (put-texts told (loop for (name) in broken
                        collect (cons name (find-text name '()))))
  (check-answers told *every-place* good)

  (loop for (name) in (list-texts)
        do (check-same (format nil "messages on ~A with its right text" name)
                       (list-told-on told name)
                       '())))

(defun check-broken (told good broken lines places)
  "Breaks some files, once in a service that knew the right texts and once in a new one. The places
keep their answers, the lines get a message, and with the right texts all is as before. Gives the
messages on the broken files."
  (put-texts told broken)

  (let ((messages (loop for (name) in broken
                        append (list-told-on told name))))
    (check-answers told places good)
    (check-messages told broken lines)
    (check-right-again told broken good)

    (with-told (fresh "fresh" broken)
      (check-answers fresh places good)
      (check-messages fresh broken lines)
      (check-right-again fresh broken good))

    messages))
