;;;; Fixes, messages, layout and colours of modules that the service mends before it reads them.

(defpackage :mended-text-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace :colours :fixes
        :told-modules))

(in-package :mended-text-tests)

(defun break-text (text &rest words)
  "The text with the first place of some words replaced."
  (loop for (old new) on words by #'cddr
        for start = (or (search old text)
                        (error "~S does not stand in the text" old))
        do (setf text (join-texts (list (subseq text 0 start)
                                        new
                                        (subseq text (+ start (length old))))))
        finally (return text)))

(defun list-all-fixes (told name)
  (let ((workspace (told-workspace told)))
    (ask-fixes workspace (make-whole-range (shown-text workspace name)) name)))

;;; Fixes

(defun test-fixes-beside-a-broken-first-line ()
  "Each fix belongs to its own message, also when several texts of a file were read."
  (with-told (told "kept" '())
    (let ((workspace (told-workspace told))
          (text (break-text *sensor-text* "limit: u16 = 100" "limit: u16 = 100;"
                            "-> High" "- > High")))
      (dolist (first-word '("module" "mdule"))
        (let ((broken (break-text text "module" first-word)))
          (put-texts told `((,*sensor* . ,broken)))

          (let ((fixes (list-all-fixes told *sensor*)))
            (check-that "the ; at the end of a line has a fix" fixes)

            (dolist (edit (loop for fix in fixes
                                append (coerce (list-edits workspace fix *sensor*) 'list)))
              (check-same "the line of the edit" (read-field edit "range" "start" "line") 8)
              (check-same "the words that it takes"
                          (string-trim " " (cut-range broken (read-field edit "range")))
                          ";"))))))))

(defun check-no-fix-from-another-file (told name text other other-text)
  (put-texts told `((,name . ,text) (,other . ,other-text)))
  (check-same (format nil "fixes for ~A" other)
              (read-fields (list-all-fixes told other) "title")
              '()))

(defun test-fixes-of-two-broken-files ()
  "A mistake that is passed over while a file is mended leaves no fix on a later message."
  (with-told (told "kept" '())
    (let* ((open-sensor (subseq (break-text *sensor-text* "when reading {" "when reading")
                                0
                                (- (length *sensor-text*) 4)))
           (sensor (join-texts (list open-sensor
                                     (list-lines "    more(x: u16) = u16 {" "        x;" "    }"
                                                 "}")))))
      (check-no-fix-from-another-file told
                                      *sensor*
                                      sensor
                                      *second*
                                      (break-text *second-text*
                                                  "module" "mdule"
                                                  (format nil "(value)~%")
                                                  (format nil "(value) = = 1~%")))
      (check-no-fix-from-another-file told
                                      *second*
                                      (break-text sensor "Sensor" "Second")
                                      *sensor*
                                      (break-text *sensor-text* "module" "mdule"
                                                  "= 100" "= = 100")))))

;;; Messages, layout, outline and colours

(defun test-unknown-name-beside-a-broken-module ()
  "It is told also while the first line of a module is broken."
  (with-told (told "kept" '())
    (loop for (old new line) in '(("Sensor::capped(begin)" "Sensor::cap(begin)" 14)
                                  ("Sensor::capped(begin)" "Sensor::capped(or_so)" 14)
                                  ("Second::twin(second)" "Second::twin(ens)" 16))
          do (put-texts told `((,*sensor* . ,(break-text *sensor-text* "module" "mdule"))
                               (,*main* . ,(break-text *main-text* old new))))
             (check-same (format nil "the lines with a message for ~A" new)
                         (mapcar #'first (list-told-on told *main*))
                         (list line)))))

(defun test-no-layout-of-a-mended-text ()
  "The text that was checked has fewer words than the one in the editor."
  (with-told (told "kept" '())
    (let ((open-text (subseq *sensor-text* 0 (- (length *sensor-text*) 2))))
      (dolist (text (list (break-text *sensor-text* "module" "mdule")
                          (format nil "~A} xx~%" open-text)
                          open-text))
        (put-texts told `((,*sensor* . ,text)))
        (check-same "the edits"
                    (ask-file (told-workspace told) "textDocument/formatting" :name *sensor*)
                    nil)))))

(defun test-colour-of-a-module-with-an-open-last-item ()
  "The brace that closes the module does not count as one of the item before it."
  (with-told (told "kept" '())
    (let* ((end (search "    } $ {" *sensor-text* :from-end t))
           (text (format nil "~A}~%" (subseq *sensor-text* 0 end))))
      (put-texts told `((,*sensor* . ,text)))
      (check-same "the colour of the module's name"
                  (loop for token in (list-tokens (told-workspace told) *sensor*)
                        when (string= (token-word token) "Sensor")
                          collect (token-kind token))
                  '("namespace")))))

(defun list-outline (told)
  "The name of each item with the names inside it."
  (loop for item across (ask-file (told-workspace told) "textDocument/documentSymbol"
                                  :name *sensor*)
        collect (cons (read-field item "name")
                      (read-fields (read-field item "children") "name"))))

(defun list-row-colours (told)
  "For each line the column, the word, the kind and the traits of its coloured words."
  (let ((rows (make-hash-table)))
    (dolist (token (list-tokens (told-workspace told) *sensor*) rows)
      (push (list (token-column token) (token-word token) (token-kind token) (token-traits token))
            (gethash (token-line token) rows)))))

(defun check-other-rows (rows good-rows line)
  (loop for other being the hash-keys of good-rows using (hash-value colours)
        unless (= other line)
          do (check-same (format nil "the colours of line ~D" other)
                         (gethash other rows)
                         colours)))

(defun test-colours-and-outline-of-a-mended-text ()
  "A line that can't be read keeps the colours of its words, and the outline keeps its form."
  (with-told (told "kept" '())
    (let ((outline (list-outline told))
          (good-rows (list-row-colours told)))
      (put-texts told `((,*sensor* . ,(break-text *sensor-text* "0..99 -> Low"
                                                  "0..99 -> -> Low"))))

      (let ((rows (list-row-colours told)))
        (check-that "the broken line has colours" (>= (length (gethash 12 rows)) 2))
        (check-other-rows rows good-rows 12))

      (put-texts told `((,*sensor* . ,(break-text *sensor-text* "module" "mdule"))))

      (let ((rows (list-row-colours told)))
        (check-that "the first line has colours" (>= (length (gethash 0 rows)) 2))
        (check-other-rows rows good-rows 0))

      (check-same "the outline" (list-outline told) outline))))

(defun test-rename-beside-a-broken-first-line ()
  "The edits stand where the broken text has the name."
  (with-told (told "kept" `((,*sensor* . ,(break-text *sensor-text* "module" "mdule"))))
    (let* ((workspace (told-workspace told))
           (changes (read-field (ask-at workspace "rename" "^capped("
                                        :more '("newName" "held"))
                                "changes")))
      (loop for (name) in (list-texts)
            for edits = (find-json changes (make-uri (locate workspace name)))
            for text = (shown-text workspace name)
            do (check-same name
                           (apply-edits text (or edits #()))
                           (replace-text text "capped" "held"))))))

(defparameter *uneven-text*
  (list-lines "reactor Main {" "    true -> {" "held) < 8 {" "}"))

(defun test-colours-of-a-text-with-an-uneven-bracket ()
  "A word in a piece that can't be read declares nothing, also when the file was read before."
  (with-workspace (workspace (make-files "build.ves" (read-source "build.ves")
                                         *main* *main-text*
                                         *sensor* *sensor-text*
                                         *second* *second-text*)
                             :editor (:ends-well nil))
    (open-file workspace)
    (check-main workspace)
    (gather-messages (workspace-editor workspace) 1)
    (show-text workspace *uneven-text*)

    (check-same "the traits of the word"
                (loop for token in (list-tokens workspace)
                      when (string= (token-word token) "held")
                        collect (token-traits token))
                '(()))))
