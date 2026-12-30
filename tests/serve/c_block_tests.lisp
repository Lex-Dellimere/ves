;;;; Blocks of C functions that name an archive by its path, and blocks with no function.

(defpackage :c-block-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace :offers :vendor))

(in-package :c-block-tests)

(defparameter *function-places* '("    vendor^_sum(first" "validate(vendor^_sum"))

(defun list-shown-lines (workspace text)
  "The first lines of the messages on a text."
  (list-first-lines (show-text workspace text)))

(defun check-right-again (workspace)
  (check-same "messages on the right text" (list-shown-lines workspace *vendor-program*) '()))

(defun is-empty (answer)
  (or (null answer)
      (is-same answer #())))

(defun find-refusal (answer)
  "What the service says when it refuses, or an empty text."
  (or (find-json answer "message") ""))

;;; The name of a C function

(defun test-c-function-is-described ()
  (with-vendor (workspace)
    (dolist (mark *function-places*)
      (let ((words (hover-text workspace mark)))
        (check-parts words (format nil "vendor_sum(first: u32, second: u32) = u32~%") "stack 64")
        (check-that "it is not called pure" (not (contains "Pure." words))))

      (check-same "the line of the definition"
                  (read-field (ask-at workspace "definition" mark) "range" "start" "line")
                  1))))

(defun test-parameters-of-a-c-function ()
  (with-vendor (workspace)
    (let ((help (ask-at workspace "signatureHelp" "vendor_sum(3, ^4")))
      (check-same "the parameters"
                  (read-fields (read-field help "signatures" 0 "parameters") "label")
                  '("first: u32" "second: u32"))
      (check-same "the parameter at the place" (read-field help "activeParameter") 1))))

(defun ask-rename (workspace mark new-name)
  (ask-at workspace "rename" mark :more (list "newName" new-name)))

(defun test-c-function-keeps-its-name ()
  (with-vendor (workspace)
    (dolist (mark *function-places*)
      (check-parts (find-refusal (ask-at workspace "prepareRename" mark)) "C code")
      (check-parts (find-refusal (ask-rename workspace mark "sum")) "C code"))

    (read-field (ask-rename workspace "vendor_sum(fi^rst" "one") "changes")))

;;; The path of an archive

(defparameter *path-places*
  '("extern c \"^parts" "parts/lib^vendor.a" "libmore.a^\"" "extern ^c"))

(defun check-place-with-no-name (workspace mark)
  (dolist (method '("definition" "documentHighlight" "references"))
    (check-that (format nil "~A gives nothing" method)
                (is-empty (ask-at workspace method mark
                                  :more (list "context"
                                              (make-json-object "includeDeclaration" t))))))

  (check-parts (find-refusal (ask-at workspace "prepareRename" mark)) "no name")
  (ask-at workspace "hover" mark))

(defun test-path-of-an-archive-is-no-name ()
  (with-vendor (workspace)
    (check-each (lambda (mark) (check-place-with-no-name workspace mark))
                *path-places*
                :name #'identity)
    (check-same "offers inside the path"
                (read-field (ask-at workspace "completion" "parts/lib^vendor.a") "items")
                #())))

(defun test-library-or-name-that-is-missing ()
  (with-vendor (workspace)
    (loop for (old new part)
            in `(("libvendor.a" "libvender.a" "parts/libvender.a, and that file can't be read")
                 (,(format nil "stack 64~%")
                  ,(format nil "stack 64~%        name \"vendor_som\"~%")
                  "defines no function vendor_som"))
          do (let ((lines (list-shown-lines workspace (replace-once *vendor-program* old new))))
               (check-same "the count of messages" (length lines) 1)
               (check-parts (first lines) part)
               (check-right-again workspace)))))

;;; The file as a whole

(defun ask-layout (workspace)
  (ask-file workspace "textDocument/formatting"
            :more (list "options" (make-json-object "tabSize" 4))))

(defun test-file-with-c-functions-as-a-whole ()
  (with-vendor (workspace)
    (check-same "the outline"
                (read-fields (ask-file workspace "textDocument/documentSymbol") "name")
                '("vendor_sum" "Main"))
    (check-that "something folds"
                (not (is-empty (ask-file workspace "textDocument/foldingRange"))))
    (check-that "words have colours"
                (not (is-empty (read-field (ask-file workspace "textDocument/semanticTokens/full")
                                           "data"))))
    (check-same "edits for a text that is laid out" (ask-layout workspace) #())))

(defun test-layout-of-c-blocks ()
  (with-vendor (workspace)
    (let ((spoilt (replace-once (replace-once *vendor-program*
                                              (format nil "more.a\" {~%}~%")
                                              (format nil "more.a\"   {~%~%  }~%"))
                                "(first:"
                                "( first :")))
      (show-text workspace spoilt)
      (check-same "the text laid out"
                  (apply-edits spoilt (ask-layout workspace))
                  *vendor-program*))))

;;; Texts that are not finished

(defparameter *second-block* "extern c \"parts/libmore.a\" {")

(defun list-half-blocks ()
  (append (loop for new in '("extern c \"parts/libmo" "extern c \"parts/libmore.a\""
                             "extern c {" "extern")
                collect (replace-once *vendor-program* *second-block* new))
          (list (replace-once *vendor-program*
                              (format nil "~A~%}" *second-block*)
                              *second-block*))))

(defun test-half-a-block ()
  (with-vendor (workspace)
    (dolist (text (list-half-blocks))
      (check-that "there is a message" (list-shown-lines workspace text))
      (check-parts (hover-text workspace "validate(vendor^_sum") "first: u32"))

    (check-right-again workspace)))

(defun test-every-beginning-of-a-c-block ()
  (with-vendor (workspace)
    (loop for size from 1 below (length *vendor-program*)
          for text = (subseq *vendor-program* 0 size)
          for more = (list "position" (find-position text size))
          do (set-text (workspace-editor workspace) (locate workspace) text)
             (ask-file workspace "textDocument/completion" :more more)

             (when (zerop (mod size 20))
               (ask-file workspace "textDocument/definition" :more more)))

    (check-right-again workspace)))

(defun test-open-brace-is-named ()
  (with-vendor (workspace)
    (let ((lines (list-shown-lines workspace
                                   (replace-once *vendor-program*
                                                 (format nil "        stack 64~%    }~%}~%")
                                                 (format nil "        stack 64~%    }~%")))))
      (check-that "a message names the block"
                  (some (lambda (line) (contains "this block is not closed" line)) lines))
      (check-that "no message wants another name"
                  (notany (lambda (line) (contains "needs another name" line)) lines)))))

;;; Figures and messages

(defun test-figures-with-and-without-an-archive ()
  (with-vendor (workspace)
    (show-text workspace (replace-once *vendor-program* "libvendor.a" "libvender.a"))
    (check-same "figures are known without the archive"
                (read-field (ask-file workspace "ves/figures") "known")
                nil)

    (show-text workspace *vendor-program*)
    (check-parts (print-json (ask-file workspace "ves/figures")) "start")
    (check-parts (hover-text workspace "validate(vendor^_sum") "vendor_sum")))

(defparameter *program-with-two-functions*
  (replace-once (replace-once *vendor-program*
                              (format nil "        stack 64~%    }~%")
                              (format nil "        stack 64~%    }~%~%~
                                           ~4Thal_delay(count: u32) = none $ {~%~
                                           ~8Tname \"HAL_Delay\"~%~
                                           ~8Tstack 64~%~
                                           ~4T}~%"))
                "        total ="
                (format nil "        hal_delay(3)~%        total =")))

(defun check-place-of-message (workspace text mark)
  "One message, which stands at the start of the words."
  (let ((told (list-told (show-text workspace text))))
    (check-same "the count of messages" (mapcar #'length told) '(1))
    (check-same (format nil "the place of ~A" mark)
                (read-field (first (first told)) "range" "start")
                (find-position text (search mark text)))))

(defun test-message-stands-at-the-name ()
  (with-vendor (workspace)
    (write-file workspace
                (replace-once *vendor-build* "[vendor_sum]" "[vendor_sum, hal_delay]")
                "build.ves")
    (check-place-of-message workspace
                            (replace-once *program-with-two-functions* "libvendor.a" "libvender.a")
                            "\"parts/libvender.a\"")
    (check-place-of-message workspace *program-with-two-functions* "\"HAL_Delay\"")
    (write-file workspace *vendor-build* "build.ves")
    (check-right-again workspace)))

(defun test-one-mistake-is-told-once ()
  (with-vendor (workspace)
    (let ((wrong-type (replace-once *vendor-program* "wrap(total, u8)" "total"))
          (wrong-archive (replace-once *vendor-program* "libvendor.a" "libvender.a")))
      (dolist (text (list wrong-type
                          (format nil "~A~%" wrong-type)
                          wrong-archive
                          (format nil "~A~%" wrong-archive)))
        (check-same "the messages of each notice"
                    (mapcar #'length (list-told (show-text workspace text)))
                    '(1))))

    (check-right-again workspace)))
