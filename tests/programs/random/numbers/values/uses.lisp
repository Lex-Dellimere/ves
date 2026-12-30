;;;; Every way to work a function out: at build time, folded, and as the program runs.

(defpackage :values-uses
  (:use :cl :ves-base/seeded-random :more-random :numbers-model :values-draft)
  (:import-from :ves-base/texts #:ends-with)
  (:export #:known #:make-known #:known-text #:example #:make-example #:use-function))

(in-package :values-uses)

(defstruct known
  "A function: the kinds it takes and gives, and its text under its name."
  name
  takes
  gives
  text
  calls-itself)

(defstruct example
  "Arguments that are known to give no fault, and what the function gives for them."
  arguments
  value)

(defun is-word-character (character)
  (or (alphanumericp character) (char= character #\_)))

(defun is-word-at (text place size)
  "Whether the piece at the place stands between two ends of words."
  (not (or (and (> place 0) (is-word-character (char text (1- place))))
           (and (< (+ place size) (length text))
                (is-word-character (char text (+ place size)))))))

(defun replace-words (text word new)
  (let ((size (length word))
        (copied 0))
    (with-output-to-string (stream)
      (loop for place = (search word text) then (search word text :start2 (1+ place))
            while place
            when (is-word-at text place size)
              do (write-string text stream :start copied :end place)
                 (write-string new stream)
                 (setf copied (+ place size)))
      (write-string text stream :start copied))))

(defun ends-in-claims (text)
  "Whether the text ends with claims behind the closing brace of a body."
  (let ((open (position #\{ text :from-end t)))
    (and open
         (not (find #\} text :start (1+ open) :end (1- (length text))))
         (ends-with "} $ " (subseq text 0 open)))))

(defun add-claim (text claim)
  (if (and (ends-with "}" text) (ends-in-claims text))
      (format nil "~a    ~a~%}" (subseq text 0 (1- (length text))) claim)
      (format nil "~a $ {~%    ~a~%}" text claim)))

(defun print-named (held name &key claim prints)
  "The function under another name, with a claim, or with a Stdout that it takes first."
  (let ((text (string-right-trim '(#\Space #\Newline #\Tab)
                                 (replace-words (known-text held) (known-name held) name))))
    (when prints
      (let ((open (position #\( text)))
        (setf text (format nil "~a(change out: Stdout, ~a"
                           (subseq text 0 open) (subseq text (1+ open))))))

    (when claim
      (setf text (add-claim text claim)))

    (format nil "~a~%~%" text)))

(defun add-named (draft held name &key claim prints)
  (add-item draft (print-named held name :claim claim :prints prints)))

(defun print-arguments (draft held arguments)
  "All arguments as they stand in the source."
  (format nil "~{~a~^, ~}"
          (loop for kind in (known-takes held)
                for value in arguments
                collect (print-written draft kind value))))

(defun mix-arguments (draft held arguments share)
  "Each argument is read as the program runs with this chance, else written."
  (format nil "~{~a~^, ~}"
          (loop for kind in (known-takes held)
                for value in arguments
                collect (if (is-chosen (draft-source draft) share)
                            (print-seen draft kind value)
                            (print-written draft kind value)))))

(defun give-result (draft held value call place)
  (let ((name (new-draft-name draft "result"))
        (kind (known-gives held)))
    (add-body-line draft (format nil "~a: ~a = ~a~%" name (find-kind-name draft kind) call))
    (show-value draft name kind value place)))

(defun work-early (draft held value call place)
  "A value outside every function."
  (let ((name (new-draft-name draft "early"))
        (kind (known-gives held)))
    (add-item draft (format nil "~a: ~a = ~a~%~%" name (find-kind-name draft kind) call))
    (show-value draft name kind value place)))

(defun add-check (draft held text value)
  (let ((kind (known-gives held)))
    (when (is-checked-kind draft kind)
      (add-item draft (format nil "check ~a(~a) == ~a~%~%"
                              (known-name held) text (print-written draft kind value))))))

(defun use-at-build (draft held samples texts)
  "Outside a function, by consteval and in a check line."
  (let ((name (known-name held))
        (value (example-value (first samples)))
        (text (first texts)))
    (add-named draft held name)

    (loop for one-text in texts
          for one in samples
          do (work-early draft held (example-value one) (format nil "~a(~a)" name one-text)
                         (format nil "~a(~a) outside a function" name one-text)))

    (unless (search "keep(" text)
      (let ((copy (format nil "at_build_~a" name)))
        (add-named draft held copy :claim "consteval")
        (give-result draft held value (format nil "~a(~a)" copy text)
                     (format nil "~a(~a) by consteval" name text))))

    (add-check draft held text value)))

(defun give-seen (draft held one share prefix words)
  "Calls the copy with the prefix on arguments of which a share is read as the program runs."
  (let ((seen (mix-arguments draft held (example-arguments one) share)))
    (give-result draft held (example-value one)
                 (format nil "~a~a(~a)" prefix (known-name held) seen)
                 words)))

(defun print-outer (draft held)
  "A function that only calls the inner copy."
  (let ((names (loop for index below (length (known-takes held))
                     collect (format nil "given_~d" index)))
        (name (known-name held)))
    (format nil "outer_~a(~{~a~^, ~}) = ~a {~%    inner_~a(~{~a~^, ~})~%}~%~%"
            name
            (loop for given in names
                  for kind in (known-takes held)
                  collect (format nil "~a: ~a" given (find-kind-name draft kind)))
            (find-kind-name draft (known-gives held))
            name
            names)))

(defun use-as-it-runs (draft held samples texts)
  "With read arguments, called once, from another function and with half of them known."
  (let ((name (known-name held))
        (first-sample (first samples))
        (text (first texts)))
    (loop for one-text in texts
          for one in samples
          do (give-seen draft held one 1d0 "" (format nil "~a(~a) as it runs" name one-text)))

    (add-named draft held (format nil "once_~a" name))
    (give-seen draft held first-sample 1d0 "once_" (format nil "~a(~a) called once" name text))

    (add-named draft held (format nil "inner_~a" name))
    (add-item draft (print-outer draft held))
    (give-seen draft held first-sample 1d0 "outer_"
               (format nil "~a(~a) in another function" name text))

    (add-named draft held (format nil "half_~a" name))
    (give-seen draft held first-sample 0.5d0 "half_" (format nil "~a(~a) half known" name text))))

(defun use-folded (draft held samples texts)
  "With known arguments in a function that prints, which is not folded away as a whole."
  (let ((name (known-name held)))
    (add-named draft held (format nil "folded_~a" name) :prints t)
    (give-result draft held (example-value (first samples))
                 (format nil "folded_~a(out, ~a)" name (first texts))
                 (format nil "~a(~a) folded" name (first texts)))

    (when (rest samples)
      (add-named draft held (format nil "twice_~a" name) :prints t)

      (loop for text in texts
            for one in samples
            repeat 2
            do (give-result draft held (example-value one)
                            (format nil "twice_~a(out, ~a)" name text)
                            (format nil "~a(~a) known, called twice" name text))))))

(defstruct looped
  "A function over lists of arguments: how many, which sample each takes and the lists."
  count
  order
  lists)

(defun add-argument-lists (draft held samples)
  (let* ((source (draft-source draft))
         (count (choose source (list (length samples) 8 9 17 33 64)))
         (order (loop repeat count
                      collect (draw-below source (length samples))))
         (lists (loop for kind in (known-takes held)
                      for index from 0
                      collect (let ((name (new-draft-name draft "list")))
                                (add-item
                                 draft
                                 (format nil "~a: [~a; ~d] = [~{~a~^, ~}]~%~%"
                                         name (find-kind-name draft kind) count
                                         (loop for place in order
                                               for one = (nth place samples)
                                               collect (print-written
                                                        draft
                                                        kind
                                                        (nth index (example-arguments one))))))
                                name))))
    (make-looped :count count :order order :lists lists)))

(defun sum-in-loop (draft held looped inside results)
  "The total of all results, which a reduce works out."
  (let ((name (known-name held))
        (total (new-draft-name draft "total")))
    (add-named draft held (format nil "summed_~a" name))
    (add-body-line draft (format nil "~a: u64 = reduce(0..~d, 0, (total, index) -> total +% ~
                                 wrap(summed_~a(~a), u64))~%"
                            total (1- (looped-count looped)) name inside))
    (show-value draft total (find-whole-kind "u64") (ldb (byte 64 0) (reduce #'+ results))
                (format nil "the total of ~a in a loop" name))))

(defun list-shown-places (count)
  (sort (remove-duplicates (list 0 (floor count 2) (1- count))) #'<))

(defun use-in-loop (draft held samples)
  "The function over lists of arguments, once for a list and once for a total."
  (when (and (rest samples)
             (every (lambda (kind) (is-loop-kind draft kind)) (known-takes held)))
    (let* ((looped (add-argument-lists draft held samples))
           (count (looped-count looped))
           (name (known-name held))
           (kind (known-gives held))
           (inside (format nil "~{~a[index]~^, ~}" (looped-lists looped)))
           (copy (format nil "looped_~a" name)))
      (add-named draft held copy)

      (let ((made (new-draft-name draft "made"))
            (results (loop for place in (looped-order looped)
                           collect (example-value (nth place samples)))))
        (add-body-line draft (format nil "~a: [~a; ~d] = map(0..~d, (index) -> ~a(~a))~%"
                                made (find-kind-name draft kind) count (1- count)
                                copy inside))

        (dolist (place (list-shown-places count))
          (show-value draft (format nil "~a[~d]" made place) kind (nth place results)
                      (format nil "~a in a loop, item ~d" name place)))

        (when (is-total-kind draft kind)
          (sum-in-loop draft held looped inside results))))))

(defun use-function (draft held samples)
  "Every way to work the function out."
  (let ((texts (loop for one in samples
                     collect (print-arguments draft held (example-arguments one)))))
    (use-at-build draft held samples texts)
    (use-as-it-runs draft held samples texts)

    (unless (known-calls-itself held)
      (use-folded draft held samples texts))

    (use-in-loop draft held samples)))
