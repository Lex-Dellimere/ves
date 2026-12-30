;;;; Folds and indents as VS Code works them out from the language settings.

(defpackage :ves-editors/vscode
  (:use :cl :ves-base :ves-base/json :ves-base/patterns :ves-editors/folding)
  (:export #:read-rules #:find-rule-indent #:list-rule-folds))

(in-package :ves-editors/vscode)

(defparameter *steps* '(("none" . 0) ("indent" . 4) ("outdent" . -4)))

(defstruct rules
  "The patterns of the settings. enter: a pattern for the line before and the step it gives."
  increase decrease enter fold-start fold-end)

(defstruct region
  "Lines that a fold may cover, while the lines are read from the last to the first.
indent: that of the lines, -1 for the whole file, or -2 for the end mark of a doc."
  indent end-above row)

(defun read-enter-rules (settings)
  "The rules for a line that goes on behind one line. Those that name the text behind are left out."
  (loop for rule across (find-json settings "onEnterRules")
        unless (nth-value 1 (find-json rule "afterText"))
          collect (cons (find-json rule "beforeText")
                        (cdr (assoc (find-json rule "action" "indent") *steps*
                                    :test #'string=)))))

(defun read-rules (path)
  (let ((settings (parse-json (read-text path))))
    (make-rules
     :increase (find-json settings "indentationRules" "increaseIndentPattern")
     :decrease (find-json settings "indentationRules" "decreaseIndentPattern")
     :enter (read-enter-rules settings)
     :fold-start (find-json settings "folding" "markers" "start")
     :fold-end (find-json settings "folding" "markers" "end"))))

(defun indent-of-closing (rules lines number)
  "The indent of a line that starts with a closing bracket: that of the line that opened it."
  (loop for above from (1- number) downto 0
        for line = (svref lines above)
        do (cond ((is-blank line))
                 ((find-match (rules-increase rules) line)
                  (return (find-indent line)))
                 ((find-match (rules-decrease rules) line)
                  (return (max 0 (- (find-indent line) 4)))))
        finally (return 0)))

(defun indent-behind (rules line)
  "The indent of a line typed behind this one."
  (let ((rule (find-if (lambda (rule) (find-match (car rule) line)) (rules-enter rules))))
    (cond (rule
           (max 0 (+ (find-indent line) (cdr rule))))
          ((find-match (rules-increase rules) line)
           (+ (find-indent line) 4))
          (t
           (find-indent line)))))

(defun find-rule-indent (rules lines number)
  "The indent of line number, typed behind the lines before it."
  (if (find-match (rules-decrease rules) (svref lines number))
      (indent-of-closing rules lines number)
      (let ((before (find-if-not #'is-blank lines :end number :from-end t)))
        (if before
            (indent-behind rules before)
            0))))

(defun close-doc (regions indent number)
  "Ends the doc whose start mark is on this line. Gives the regions left and the last line of the
doc, or NIL when no end mark was seen."
  (let ((doc (member -2 regions :key #'region-indent)))
    (when doc
      (values (cons (make-region :indent indent :end-above number :row number) (rest doc))
              (region-row (first doc))))))

(defun close-deeper (regions indent)
  "Drops the regions that are indented further, and gives the rest."
  (member-if (lambda (region) (<= (region-indent region) indent)) regions))

(defun list-rule-folds (rules lines)
  "The first and last line of each fold."
  (let ((folds '())
        (regions (list (make-region :indent -1 :end-above (length lines) :row (length lines)))))
    (flet ((enter-line (line number)
             (let ((indent (find-indent line)))
               (when (> (region-indent (first regions)) indent)
                 (setf regions (close-deeper regions indent))

                 (let ((last (1- (region-end-above (first regions)))))
                   (when (> last number)
                     (push (cons number last) folds))))

               (if (= (region-indent (first regions)) indent)
                   (setf (region-end-above (first regions)) number)
                   (push (make-region :indent indent :end-above number :row number)
                         regions)))))
      (loop for number from (1- (length lines)) downto 0
            for line = (svref lines number)
            unless (is-blank line)
              do (multiple-value-bind (left last)
                     (and (find-match (rules-fold-start rules) line)
                          (close-doc regions (find-indent line) number))
                   (cond (left
                          (setf regions left)
                          (push (cons number last) folds))
                         ((and (not (find-match (rules-fold-start rules) line))
                               (find-match (rules-fold-end rules) line))
                          (push (make-region :indent -2 :end-above number :row number) regions))
                         (t
                          (enter-line line number))))))

    folds))
