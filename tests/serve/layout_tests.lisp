;;;; The layout of a whole file and of some of its lines.

(defpackage :layout-tests
  (:use :cl :ves-base :ves-base/json :checks :text-places :editor :workspace))

(in-package :layout-tests)

(defparameter *sensor* "src/tools/sensor.ves")
(defparameter *options* (make-json-object "tabSize" 4 "insertSpaces" t))

(defun ask-layout (workspace)
  "The edits for the whole file, or NIL."
  (ask-file workspace "textDocument/formatting" :name *sensor* :more (list "options" *options*)))

(defun ask-layout-of (workspace range)
  (ask-file workspace "textDocument/rangeFormatting"
            :name *sensor*
            :more (list "options" *options* "range" range)))

(defun put-text (workspace text)
  (set-text (workspace-editor workspace) (locate workspace *sensor*) text))

(defmacro with-sensor ((workspace text) &body body)
  "Binds the project sensor and the text of its module, which is laid out."
  `(with-workspace (,workspace (copy-project "sensor"))
     (let ((,text (open-file ,workspace :name *sensor*)))
       ,@body)))

;;; The whole file

(defun list-spoilt-lines ()
  (list (list (format nil "            0..99 -> Low~%")
              (format nil "      0..99   ->    Low~%"))
        (list (format nil "    level_of(kind: Sort) = u32 {~%")
              (format nil "  level_of( kind :Sort )=u32 {~%~%~%"))))

(defun test-layout-of-a-file ()
  (with-sensor (workspace text)
    (check-same "edits for a file that is laid out" (ask-layout workspace) #())

    (loop for (clean spoilt) in (list-spoilt-lines)
          do (put-text workspace (replace-once text clean spoilt))
             (check-same (format nil "the text after ~S" spoilt)
                         (apply-edits (shown-text workspace *sensor*) (ask-layout workspace))
                         text))))

(defun test-no-layout-of-a-broken-file ()
  (with-sensor (workspace text)
    (put-text workspace (replace-once text "0..99 -> Low" "0..99 -> -> Low"))
    (check-same "edits for a text with an error" (ask-layout workspace) nil)))

;;; Some lines

(defun spoil-row (row chance)
  "The words of the line with other spaces."
  (let ((indent (draw-below chance 9))
        (sign (choose chance '(" = " "  =  "))))
    (format nil "~A~A"
            (make-string indent :initial-element #\Space)
            (replace-text (string-trim " " row) " = " sign))))

(defun can-spoil (row)
  (and (string/= (string-trim " " row) "")
       (not (contains "\"" row))))

(defun spoil-rows (rows chance)
  (loop for row in rows
        collect (if (and (can-spoil row)
                         (< (draw-fraction chance) 0.4d0))
                    (spoil-row row chance)
                    row)))

(defun is-edit-near (edit first end)
  "Whether it changes something in the lines from first to end, or nothing at all."
  (let ((from (read-field edit "range" "start"))
        (to (read-field edit "range" "end")))
    (or (is-same from to)
        (and (< (position-line from) end)
             (> (position-line to) first)))))

(defun check-layout-of-lines (workspace text spoilt first end)
  "Laying out some lines and then the rest gives what laying out the whole file gives."
  (put-text workspace spoilt)

  (let* ((edits (ask-layout-of workspace (make-line-range first end)))
         (partly (apply-edits spoilt edits)))
    (check-that (format nil "edits only in the lines ~D to ~D: ~A" first end (print-json edits))
                (every (lambda (edit) (is-edit-near edit first end)) edits))
    (check-same (format nil "the lines ~D to ~D" first end)
                (subseq (split-rows partly) first end)
                (subseq (split-rows text) first end))
    (put-text workspace partly)
    (check-same "the text after the rest" (apply-edits partly (ask-layout workspace)) text)))

(defun test-layout-of-some-lines ()
  (with-sensor (workspace text)
    (check-same "edits for lines that are laid out"
                (ask-layout-of workspace (make-line-range 0 999))
                #())

    (loop with chance = (make-chance 7)
          with rows = (split-rows text)
          with start = (1+ (position-if (lambda (row) (contains "module Tools" row)) rows))
          with last = (1- (length rows))
          repeat 12
          do (let* ((spoilt (join-rows (append (subseq rows 0 start)
                                               (spoil-rows (subseq rows start) chance))))
                    (first (draw-range chance start last))
                    (end (min (+ first (draw-range chance 1 12)) last)))
               (check-layout-of-lines workspace text spoilt first end)))))

(defparameter *call*
  "        reduce(list, 0, (sum_now, item) -> sum_now +| item)")

(defparameter *long-call*
  (join-rows '("        reduce("
               "            list,"
               "            0,"
               "            (sum_now, item) -> sum_now +| item,"
               "        )")))

(defun test-layout-of-a-call-over-many-lines ()
  "One of its lines stands for the whole call, and a line elsewhere stays as it is."
  (with-sensor (workspace text)
    (let* ((wanted (replace-once text "0..99 -> Low" "0..99   -> Low"))
           (given (replace-once wanted *call* *long-call*))
           (line (position-line (find-mark given "^            0,"))))
      (put-text workspace given)

      (let ((range (make-range (make-position line 0) (make-position line 9))))
        (check-same "the text after the edits"
                    (apply-edits given (ask-layout-of workspace range))
                    wanted)))))
