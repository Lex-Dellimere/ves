;;;; A part: functions, the lines that call them, and what each line has to print.

(in-package :arm64-list-sums)

(defstruct part
  name
  (functions nil)
  (calls nil)
  (wanted nil)
  (least 0)
  (owned "")
  (ends "ends with 0"))

(defun fill-names (text &rest pairs)
  "The text with each name replaced, pair by pair, and then ROOM and SEED."
  (loop for (name value) on pairs by #'cddr
        do (setf text (replace-text text name (format nil "~A" value))))

  (replace-text (replace-text text "ROOM" (format nil "~D" list-room))
                "SEED"
                (format nil "~D" *seed*)))

(defun add-function (part text least &rest pairs)
  "Adds a function that has to hold at least so many vector loops."
  (push (apply #'fill-names text pairs) (part-functions part))
  (incf (part-least part) least))

(defun add-lines (part text)
  (push text (part-calls part)))

(defun add-call (part text)
  (add-lines part (format nil "        shown(out, wrap(~A, u64))~%" text)))

(defun add-wanted (part key value)
  (push (cons key (format nil "~D" (take-long value))) (part-wanted part)))

(defun add-loop (part low high lines)
  "A loop over count. The last line is what it prints."
  (let ((body (format nil "~{            ~A~%~}            shown(out, wrap(~A, u64))~%"
                      (butlast lines)
                      (first (last lines)))))
    (add-lines part (format nil "        for count in ~D..~D {~%~A        }~%~%" low high body))))

(defun finish-part (part)
  "Puts all into the order in which it was added."
  (setf (part-functions part) (reverse (part-functions part)))
  (setf (part-calls part) (reverse (part-calls part)))
  (setf (part-wanted part) (reverse (part-wanted part)))

  part)
