;;;; A Ves module as tokens with the partner of each bracket, and the items that it holds.

(require :base (merge-pathnames "../base.lisp" *load-truename*))
(require :tokens (merge-pathnames "tokens.lisp" *load-truename*))

(defpackage :modules
  (:use :cl :tokens)
  (:import-from :ves-base #:split-text)
  (:import-from :ves-base/patterns #:find-match #:replace-matches)
  (:export #:module #:module-text #:module-tokens #:read-module #:read-word #:read-words
           #:find-partner #:is-opening #:is-closing #:find-start #:find-end #:find-line
           #:pass-part #:list-level #:list-spans #:list-parts #:list-statements
           #:item #:item-first #:item-last #:item-name #:list-items #:is-function
           #:find-function-body #:list-claimed-places #:name-module #:list-signatures))

(in-package :modules)

(defstruct module
  "partners holds the place of the other bracket for each token that is one."
  text tokens partners)

(defstruct (item (:constructor make-item (first last name)))
  "first and last are places of tokens."
  first last name)

(defparameter *openings* '("(" "[" "{"))
(defparameter *closings* '(")" "]" "}"))

(defun is-opening (word)
  (member word *openings* :test #'string=))

(defun is-closing (word)
  (member word *closings* :test #'string=))

(defun pair-brackets (tokens)
  (loop with partners = (make-array (length tokens) :initial-element nil)
        with waiting = '()
        for token across tokens
        for place from 0
        do (cond ((is-opening (token-text token)) (push place waiting))
                 ((is-closing (token-text token))
                  (let ((start (pop waiting)))
                    (setf (aref partners start) place)
                    (setf (aref partners place) start))))
        finally (return partners)))

(defun read-module (text)
  (let ((tokens (list-tokens text)))
    (make-module :text text :tokens tokens :partners (pair-brackets tokens))))

(defun read-word (module place)
  "The text of a token. Outside the module a line ends."
  (let ((tokens (module-tokens module)))
    (if (< -1 place (length tokens))
        (token-text (aref tokens place))
        *line-end*)))

(defun find-partner (module place)
  (aref (module-partners module) place))

(defun find-start (module place)
  (token-start (aref (module-tokens module) place)))

(defun find-end (module place)
  (token-end (aref (module-tokens module) place)))

(defun read-words (module first last)
  "The source from one token to another."
  (subseq (module-text module) (find-start module first) (find-end module last)))

(defun find-line (module place)
  "Lines count from 1."
  (1+ (count #\Newline (module-text module) :end (find-start module place))))

(defun is-line-end (module place)
  (string= (read-word module place) *line-end*))

(defun pass-part (module place)
  "The place behind a token, or behind the partner of a bracket."
  (1+ (if (is-opening (read-word module place))
          (find-partner module place)
          place)))

(defun list-level (module first last)
  "The places from first to last that are in no bracket."
  (loop with place = first
        while (<= place last)
        collect place
        do (setf place (pass-part module place))))

(defun pass-line (module place end)
  "The place where a statement ends that starts here. A bracket may hold line ends."
  (loop while (and (< place end) (not (is-line-end module place)))
        do (setf place (pass-part module place)))

  place)

(defun list-line-spans (module place end)
  "The first and last token of each statement or row up to the end."
  (loop while (< place end)
        if (is-line-end module place)
          do (incf place)
        else
          collect (let ((first place))
                    (setf place (pass-line module place end))
                    (list first (1- place)))))

(defun list-statements (module opening)
  "The first and last token of each statement or row in a block."
  (list-line-spans module (1+ opening) (find-partner module opening)))

(defun list-spans (module opening)
  "The first and last token of each part between commas inside a bracket."
  (loop with spans = '()
        with first = nil
        with last = nil
        with end = (find-partner module opening)
        for place = (1+ opening) then (1+ place)
        while (<= place end)
        do (let ((word (read-word module place)))
             (cond ((or (string= word ",") (= place end))
                    (when first
                      (push (list first last) spans))

                    (setf first nil))
                   ((string/= word *line-end*)
                    (setf first (or first place))
                    (setf last (1- (pass-part module place)))
                    (setf place last))))
        finally (return (nreverse spans))))

(defun list-parts (module opening)
  (loop for (first last) in (list-spans module opening)
        collect (read-words module first last)))

;;; Items

(defun find-item-name (module first)
  (read-word module (if (string= (read-word module first) "type")
                        (1+ first)
                        first)))

(defun list-items (module)
  (let ((opening (position "{" (module-tokens module) :key #'token-text :test #'string=)))
    (loop for (first last) in (list-statements module opening)
          collect (make-item first last (find-item-name module first)))))

(defun is-function (module first)
  (and (lower-case-p (char (read-word module first) 0))
       (string= (read-word module (1+ first)) "(")))

(defun find-function-body (module first last)
  "The place of the brace that opens the body of a function, or nil."
  (loop with place = (1+ (find-partner module (1+ first)))
        while (<= place last)
        when (string= (read-word module place) "{")
          return place
        do (setf place (pass-part module place))))

(defun list-claimed-places (module)
  "A table of the places inside the blocks behind $, which hold no work of the program."
  (loop with claimed = (make-hash-table)
        for place below (length (module-tokens module))
        when (and (string= (read-word module place) "$")
                  (string= (read-word module (1+ place)) "{"))
          do (loop for inside from place to (find-partner module (1+ place))
                   do (setf (gethash inside claimed) t))
        finally (return claimed)))

;;; Names and signatures

(defun name-module (text)
  "The last part of the name of the module."
  (first (last (split-text (second (find-match "(?:^|\\n)module (\\S+) \\{" text)) "::"))))

(defun read-parameter-type (parameter)
  "The mode and the type of a parameter, without the limit of a list."
  (let* ((name (first (find-match "\\s*\\w+:\\s*" parameter)))
         (place (search name parameter))
         (rest (concatenate 'string
                            (subseq parameter 0 place)
                            " "
                            (subseq parameter (+ place (length name))))))
    (string-trim '(#\Space #\Newline) (replace-matches "\\.\\.\\w+\\]" rest "..]"))))

(defun list-signatures (text)
  "Pairs of Module::name and the types of its parameters, one for each function."
  (loop with module = (read-module text)
        with module-name = (name-module text)
        for item in (list-items module)
        for first = (item-first item)
        when (is-function module first)
          collect (cons (format nil "~A::~A" module-name (item-name item))
                        (mapcar #'read-parameter-type (list-parts module (1+ first))))))

(provide :modules)
