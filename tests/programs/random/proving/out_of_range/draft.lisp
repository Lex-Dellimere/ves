;;;; A program as it stands, with the lines that are taken out and what its calls give.

(defpackage :out-of-range-draft
  (:use :cl :out-of-range-model)
  (:import-from :routines #:make-program)
  (:export #:draft #:make-draft #:draft-functions #:draft-wanted #:draft-first-lines
           #:list-calls #:print-draft))

(in-package :out-of-range-draft)

(defstruct draft
  "The wanted results and the first line of each function are those of the text printed last."
  declarations
  functions
  (wanted '())
  (first-lines '()))

(defun list-calls (draft)
  "Each call as the place of its function, its number and its items."
  (loop for function in (draft-functions draft)
        for place from 0
        append (loop for (number items) in (random-function-calls function)
                     collect (list place number items))))

(defun find-margin (text)
  (subseq text 0 (or (position-if-not (lambda (letter) (char= letter #\Space)) text)
                     (length text))))

(defun print-shown-lines (lines)
  "The texts of the lines, with 1 added to the sum in place of each one that is taken out."
  (let ((skipped 0))
    (loop for line in lines
          collect (cond
                    ((plusp skipped)
                     (decf skipped)
                     "")
                    ((line-is-taken-out line)
                     (setf skipped (1- (line-span line)))
                     (format nil "~asum = sum +% 1" (find-margin (line-text line))))
                    (t (line-text line))))))

(defun print-functions (draft)
  "The text above the reactor, and as a second value the line on which each function starts."
  (let ((text (draft-declarations draft))
        (first-lines '()))
    (dolist (function (draft-functions draft))
      (push (+ (count #\Newline text) 2) first-lines)
      (setf text (format nil "~a~%~{~a~%~}" text
                         (print-shown-lines (random-function-lines function)))))

    (values text (reverse first-lines))))

(defun print-call (call count)
  (destructuring-bind (place number items) call
    (format nil "            ~d -> Show::unsigned(out, f~d(z +% ~d, [~{~d~^, ~}]))~%"
            count place number items)))

(defun print-reactor (calls)
  (format nil "~%zero: atomic u32 = 0

reactor Main {
    owns out: Stdout = stdout
    owns given: Arguments = arguments

    on start {
        z = Atomic::read(zero)
        when Linux::argument_count(given) {
~{~a~}            _ -> none
        }

        Linux::exit(0)
    }
}
"
          (loop for call in calls
                for count from 1
                collect (print-call call count))))

(defun find-promise-line (declarations)
  "The line of the promise, on which its fault is."
  (1+ (count #\Newline declarations :end (search "promised(x" declarations))))

(defun print-result (result function first-line declarations)
  "A result of a call as words: the value, or the code and the line of the fault."
  (ecase (first result)
    (:value (format nil "value ~d" (second result)))
    (:fault
     (destructuring-bind (line code) (rest result)
       (format nil "fault ~a ~d"
               code
               (if (eq line :promise)
                   (find-promise-line declarations)
                   (+ first-line (position line (random-function-lines function)))))))))

(defun forget-passed (draft)
  (dolist (function (draft-functions draft))
    (dolist (line (random-function-lines function))
      (setf (line-is-passed line) nil))))

(defun run-calls (draft)
  "What the model says of each call, which also notes the checks that are passed."
  (forget-passed draft)

  (loop for (place number items) in (list-calls draft)
        for function = (nth place (draft-functions draft))
        collect (print-result (run-call function number items)
                              function
                              (nth place (draft-first-lines draft))
                              (draft-declarations draft))))

(defun print-draft (draft)
  "The program of the draft. The draft keeps what its calls give."
  (multiple-value-bind (text first-lines) (print-functions draft)
    (setf (draft-first-lines draft) first-lines)
    (setf (draft-wanted draft) (run-calls draft))

    (make-program :text (concatenate 'string text (print-reactor (list-calls draft)))
                  :wanted (draft-wanted draft)
                  :proof "Flow"
                  :shared-files '("show.ves"))))
