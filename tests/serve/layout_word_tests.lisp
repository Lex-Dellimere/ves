;;;; The colours of the words that say where a field of a layout lies and what may be done with it.

(defpackage :layout-word-tests
  (:use :cl :ves-base :checks :text-places :workspace :colours))

(in-package :layout-word-tests)

(defparameter *program* (read-source "layout_words.ves"))

(defparameter *words*
  '(("keyword"
     "^at bit 5" "^bit 5" "bit 5 ^read" "bit 6 ^read" "read ^write" "^width 1" "^at byte 0"
     "^byte 4" "^after status" "^big" "^little" "^length payload" "^checksum" "^from order"
     "^at 0x5006")
    ("modifier" "^acknowledge" "^consume")
    ("property"
     "    ^read: bool" "status.^read" "    ^length: u32" "    ^width: u32" "read.^width"
     "read.^length")
    ("parameter" "area(^width" "    ^width *| read" "*| ^read")
    ("variable" "    ^after = read" "+| ^after"))
  "Each kind with places in the program, whose word starts at the ^.")

(defmacro with-layouts ((workspace text) &body body)
  `(with-workspace (,workspace (make-files "build.ves" (read-source "build_feather.ves")
                                           *main* ,text))
     (open-file ,workspace)
     ,@body))

(defun find-kind (tokens text mark)
  (let ((token (find-token tokens (find-mark text mark))))
    (and token (token-kind token))))

(defun check-colours (workspace text)
  (let ((tokens (list-tokens workspace)))
    (loop for (kind . marks) in *words*
          do (check-each (lambda (mark)
                           (check-same "the colour" (find-kind tokens text mark) kind))
                         marks
                         :name #'identity))))

(defun test-words-of-a-layout-have-a-colour ()
  (with-layouts (workspace *program*)
    (check-main workspace)
    (check-same "messages of the build" (list-refusals workspace) '())
    (check-colours workspace *program*)))

(defun test-words-of-a-layout-have-a-colour-beside-an-error ()
  (let ((broken (replace-once *program* "    count: u16 big" "    count: ")))
    (with-layouts (workspace broken)
      (check-same "a word behind the error"
                  (find-kind (list-tokens workspace) broken "^little")
                  "keyword")
      (check-same "a modifier"
                  (find-kind (list-tokens workspace) broken "^consume")
                  "modifier"))))
