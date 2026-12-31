;;;; The operators: how each is written in Ves and what it gives. {x} and {y} are its sides.

(in-package :operators)

(defstruct form
  text
  act
  (exact nil))

(defun spell-truth (holds)
  (if holds "true" "false"))

(defun list-forms (integer-type)
  (flet ((wrapping (text exact)
           (make-form :text text
                      :act (lambda (left right)
                             (wrap-value (funcall exact left right) integer-type))
                      :exact exact))
         (clamping (act)
           (lambda (left right)
             (clamp-value (funcall act left right) integer-type))))
    (append
     (list (wrapping "{x} +% {y}" #'+)
           (wrapping "{x} -% {y}" #'-)
           (wrapping "{x} *% {y}" #'*)
           (make-form :text "{x} +| {y}" :act (clamping #'+))
           (make-form :text "{x} -| {y}" :act (clamping #'-))
           (make-form :text "{x} *| {y}" :act (clamping #'*))
           (make-form :text "{x} & {y}" :act #'logand)
           (make-form :text "{x} | {y}" :act #'logior)
           (make-form :text "{x} ^ {y}" :act #'logxor)
           (make-form :text "min([{x}, {y}])" :act #'min)
           (make-form :text "max([{x}, {y}])" :act #'max))
     (when (< (type-bits integer-type) 64)
       (list (make-form :text "{x} + {y}" :act #'+)
             (make-form :text "{x} - {y}" :act #'-)
             (make-form :text "{x} * {y}" :act #'*))))))

(defun list-comparisons ()
  (loop for (mark holds) in (list (list "==" #'=)
                                  (list "!=" #'/=)
                                  (list "<" #'<)
                                  (list "<=" #'<=)
                                  (list ">" #'>)
                                  (list ">=" #'>=))
        collect (let ((test holds))
                  (make-form :text mark
                             :act (lambda (left right)
                                    (spell-truth (funcall test left right)))))))

(defun fill-form (text left right)
  (replace-text (replace-text text "{x}" left) "{y}" right))
