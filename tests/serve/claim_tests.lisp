;;;; What the service offers and says inside the $ block of each kind of item.

(defpackage :claim-tests
  (:use :cl :ves-base :checks :text-places :workspace :offers :colours :fixes :vendor))

(in-package :claim-tests)

(defparameter *limits* '("stack" "cycles" "bytes" "energy"))

(defun add-item (&rest lines)
  "The program with an item behind it."
  (format nil "~A~%~A" *vendor-program* (apply #'list-lines lines)))

(defparameter *offers*
  `(("a C function"
     ,(replace-once *vendor-program* (format nil "stack 64~%") (format nil "^~%"))
     ("public" "stack" "name"))
    ("the rest of a C function"
     ,(replace-once *vendor-program*
                    (format nil "stack 64~%")
                    (format nil "stack 64~%        ^~%"))
     ("public" "name"))
    ("a reaction"
     ,(replace-once *vendor-program*
                    (format nil "u8))~%    }~%")
                    (format nil "u8))~%    } $ {~%        ^~%    }~%"))
     (,@*limits* "priority" "deadline" "gap" "overrun"))
    ("a function"
     ,(add-item "add(" "    first: u32," ") = u32 {" "    first" "} $ {" "    ^" "}")
     ("public" ,@*limits* "decreases" "depth" "consteval" "vectorized" "naked" "region"))
    ("a type"
     ,(add-item "type Port: record {" "    a: u8" "} $ {" "    public" "    ^" "}")
     ("region" "align" "linear" "release" "sealed" "open" "kept"))
    ("a value"
     ,(add-item "limit: u32 = 3 $ {" "    ^" "}")
     ("public" "region" "linear" "zeroed" "little" "output" "input" "analog" "open_drain"
      "two_way" "interrupt" "pins")))
  "An item, the program with a ^ in its block, and all words that are offered there.")

(defun test-offers-in-the-block-of-an-item ()
  (with-vendor (workspace)
    (check-each (lambda (row)
                  (destructuring-bind (title marked wanted) row
                    (declare (ignore title))
                    (check-same "the words" (list-labels (ask-offers workspace marked)) wanted)))
                *offers*)))

(defun test-words-of-a-block-are-described ()
  (with-vendor (workspace)
    (loop for (text mark part)
            in `((,*vendor-program* "        sta^ck 64" "The most bytes of stack")
                 (,(add-item "limit: u32 = 3 $ {" "    public" "}") "    pub^lic" "other modules")
                 (,(add-item "stack: u32 = 3") ,(format nil "~%sta^ck: u32") "Its value is 3"))
          do (show-text workspace text)
             (check-parts (hover-text workspace mark) part))))

(defparameter *keywords*
  '("^c \"parts/libvendor" "^stack 64" "^name \"" "on ^start" "^frame hull" "^unit turns"))

(defun test-words-of-a-block-have-the-colour-of-a-keyword ()
  (with-vendor (workspace)
    (let ((text (format nil "~A~%frame hull~%unit turns~%"
                        (replace-once *vendor-program*
                                      (format nil "stack 64~%")
                                      (format nil "stack 64~%        name \"vendor_sum\"~%")))))
      (show-text workspace text)

      (let ((tokens (list-tokens workspace)))
        (check-each (lambda (mark)
                      (check-same "the colour"
                                  (token-kind (or (find-token tokens (find-mark text mark))
                                                  (error "it has no colour")))
                                  "keyword"))
                    *keywords*
                    :name #'identity)))))
