;;;; Every name of a project gets another one, after which the project still has to be right.

(defpackage :rename-tests
  (:use :cl :ves-base :ves-base/json :checks :parts :text-places :editor :workspace :colours
        :test-programs))

(in-package :rename-tests)

(defun ask-new-name (workspace position new-name name)
  (ask-file workspace "textDocument/rename"
            :name name
            :more (list "position" position "newName" new-name)))

(defun ask-readiness (workspace position name)
  "What stands at the place, or NIL when nobody may rename it."
  (let ((answer (ask-file workspace "textDocument/prepareRename"
                          :name name
                          :more (list "position" position))))
    (and answer
         (not (nth-value 1 (find-json answer "code")))
         answer)))

(defun list-changed-texts (workspace answer names)
  "Each file that the answer changes, with its new text. It may change no file but the named ones."
  (loop for uri being the hash-keys of (read-field answer "changes") using (hash-value edits)
        for name = (find uri names
                         :key (lambda (name) (make-uri (locate workspace name)))
                         :test #'string=)
        do (check-that (format nil "~A is a file of the project" uri) name)
        collect (cons name (apply-edits (shown-text workspace name) edits))))

;;; The project sensor, name by name

(defparameter *sensor-files* '("src/main.ves" "src/tools/sensor.ves"))
(defparameter *nameless-kinds* '("keyword" "string" "comment"))

(defun list-declared-names (workspace name)
  (remove-if-not (lambda (token)
                   (and (has-trait "declaration" token)
                        (not (member (token-kind token) *nameless-kinds* :test #'string=))
                        (ask-readiness workspace (find-token-position token) name)))
                 (list-tokens workspace name)))

(defun find-token-position (token)
  (make-position (token-line token) (token-column token)))

(defun make-name-like (word)
  "A new name with a capital where the old one has it."
  (if (upper-case-p (char word 0))
      "Zzx"
      "zzx"))

(defun check-rename (workspace token name)
  (let ((answer (ask-new-name workspace
                              (find-token-position token)
                              (make-name-like (token-word token))
                              name)))
    (loop for (changed . text) in (list-changed-texts workspace answer *sensor-files*)
          do (write-file workspace text changed))

    (unwind-protect
         (check-same "messages of the build" (list-refusals workspace :kinds '("error[")) '())
      (dolist (changed *sensor-files*)
        (write-file workspace (shown-text workspace changed) changed)))))

(defun test-renames-in-one-project ()
  (with-workspace (workspace (copy-project "sensor"))
    (dolist (name *sensor-files*)
      (open-file workspace :name name))

    (check-main workspace)

    (let ((names (loop for name in *sensor-files*
                       append (loop for token in (list-declared-names workspace name)
                                    collect (list token name)))))
      (check-that "there are 20 names or more" (>= (length names) 20))
      (check-each (lambda (row)
                    (check-rename workspace (first row) (second row)))
                  names
                  :name (lambda (row) (token-word (first row)))))))

;;; Renamed programs are the same byte for byte, apart from a name that stands in them

(defparameter *programs*
  '("live/projects/ticker" "programs/reactor_ports" "programs/rules_on_records"
    "programs/packets" "programs/linear_lists" "programs/reactor_first_values"
    "live/projects/board" "serve/projects/sensor" "serve/projects/names"
    "serve/projects/frames" "programs/text_holds_values" "programs/journals"))

(defparameter *letters* "zqxjkvwy")

(defun build-program (folder)
  "The bytes of the program. It is a fault when the build ends with an error."
  (let ((made (join-path folder "build")))
    (when (is-folder made)
      (delete-folder made))

    (let ((outcome (run-ves "build" folder)))
      (unless (has-succeeded outcome)
        (error "the build says ~A" (cut-text (outcome-errors outcome) 300))))

    (read-bytes (join-path made "program"))))

(defun make-other-name (old turn)
  "A name of the same length and form."
  (let ((new (map 'string
                  (lambda (letter index)
                    (if (char= letter #\_)
                        #\_
                        (char *letters* (mod (+ index turn) (length *letters*)))))
                  old
                  (loop for index below (length old) collect index))))
    (when (upper-case-p (char old 0))
      (setf (char new 0) (char-upcase (char new 0))))

    new))

(defun find-name-end (one other index old new)
  "Where a name ends that stands around the index, the old one in one program and the new one in the
other, or NIL."
  (loop for start from (max 0 (- index (length old) -1)) to index
        for end = (+ start (length old))
        when (and (<= end (length one))
                  (not (mismatch old one :start2 start :end2 end))
                  (not (mismatch new other :start2 start :end2 end)))
          return end))

(defun is-same-but-names (one other old new)
  (and (= (length one) (length other))
       (loop with old-bytes = (encode-text old)
             with new-bytes = (encode-text new)
             for index = (mismatch one other)
               then (mismatch one other :start1 end :start2 end)
             for end = (and index (find-name-end one other index old-bytes new-bytes))
             while index
             always end)))

(defun is-name-letter (letter)
  (or (char= letter #\_)
      (and (< (char-code letter) 128)
           (alphanumericp letter))))

(defun list-name-offsets (text)
  (loop for index below (length text)
        for letter = (char text index)
        when (and (is-name-letter letter)
                  (not (digit-char-p letter))
                  (or (zerop index)
                      (not (is-name-letter (char text (1- index))))))
          collect index))

(defun note-covered (workspace answer names covered)
  "Keeps the places that the answer renames, since they need no turn of their own."
  (loop for uri being the hash-keys of (read-field answer "changes") using (hash-value edits)
        for name = (find uri names
                         :key (lambda (name) (make-uri (locate workspace name)))
                         :test #'string=)
        do (loop for edit across edits
                 do (setf (gethash (print-json (vector name (read-field edit "range" "start")))
                                   covered)
                          t))))

(defun ask-any-new-name (workspace position old name)
  "The first new name that is free, and the edits for it."
  (loop for turn below 6
        for new = (make-other-name old turn)
        for answer = (ask-new-name workspace position new name)
        when (nth-value 1 (find-json answer "changes"))
          return (values new answer)))

(defun check-renamed-program (workspace program old new texts)
  "Builds the project with other texts, and puts the old ones back."
  (loop for (name . text) in texts
        do (write-file workspace text name))

  (unwind-protect
       (check-that (format nil "~A as ~A leaves the program as it is" old new)
                   (is-same-but-names program (build-program (workspace-folder workspace)) old new))
    (loop for (name) in texts
          do (write-file workspace (shown-text workspace name) name))))

(defun list-names-to-change (workspace names)
  "Each name once: its old and its new form, and the files that change."
  (let ((covered (make-hash-table :test 'equal))
        (changes '()))
    (dolist (name (remove-if #'is-shared-file names) (reverse changes))
      (dolist (offset (list-name-offsets (shown-text workspace name)))
        (let ((position (find-position (shown-text workspace name) offset)))
          (unless (gethash (print-json (vector name position)) covered)
            (let ((ready (ask-readiness workspace position name)))
              (when ready
                (let ((old (read-field ready "placeholder")))
                  (multiple-value-bind (new answer)
                      (ask-any-new-name workspace position old name)
                    (when answer
                      (note-covered workspace answer names covered)
                      (push (list old new (list-changed-texts workspace answer names))
                            changes))))))))))))

(defun is-shared-file (name)
  (member (base-name name) '("show.ves" "build.ves") :test #'string=))

(defun list-sources (folder)
  (append (loop for file in (list-files (join-path folder "src") :pattern "*.ves" :is-deep t)
                collect (join-path "src" file))
          '("build.ves")))

(defun count-renames (name)
  "Renames each name of a program and compares what the build makes. Gives how many there were."
  (with-work-folder (folder)
    (assemble-program name folder)

    (with-workspace (workspace folder)
      (let ((program (build-program folder))
            (names (list-sources folder)))
        (dolist (file names)
          (open-file workspace :name file))

        (check-main workspace)

        (let ((changes (list-names-to-change workspace names)))
          (check-each (lambda (change)
                        (destructuring-bind (old new texts) change
                          (check-renamed-program workspace program old new texts)))
                      changes)

          (length changes))))))

(defun test-renamed-programs-stay-the-same ()
  (let ((count (reduce #'+ (run-jobs #'count-renames *programs*))))
    (check-that (format nil "80 names or more were renamed, here ~D" count) (>= count 80))))

(defun test-uses-of-the-counter ()
  "It stands in five places, one of them inside a text."
  (assemble-program "live/projects/ticker" (join-path *work-folder* "ticker"))

  (with-workspace (workspace (join-path *work-folder* "ticker"))
    (open-file workspace)
    (check-main workspace)

    (let ((uses (ask-file workspace "textDocument/references"
                          :more (list "position" (make-position 2 8)
                                      "context" (make-json-object "includeDeclaration" t)))))
      (check-same "the lines of the uses"
                  (sort (read-fields uses "range" "start" "line") #'<)
                  '(2 5 5 6 7)))))
