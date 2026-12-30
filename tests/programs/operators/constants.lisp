;;;; The program in which one side of each operator is a constant.

(in-package :operators)

(defstruct step-of-constant
  line
  act)

(defun list-constants (integer-type)
  "The edge values and some small numbers, each once and in order."
  (let ((edges (list-edges integer-type))
        (small (if (type-is-signed integer-type)
                   '(3 5 8 16 64 100 127 -2 -8 -100)
                   '(3 5 8 16 64 100 127))))
    (sort (remove-duplicates (append edges small)) #'<)))

(defun can-wrap (integer-type exact)
  "Whether a value of the type takes the exact result out of it. exact: linear in that value."
  (and exact
       (< (type-bits integer-type) 64)
       (loop for value in (list (find-least integer-type) (find-most integer-type))
             thereis (let ((result (funcall exact value)))
                       (/= result (clamp-value result integer-type))))))

(defun widen-wrap (integer-type text)
  "The compiler wants a cast that says where a wrap ends before the value widens."
  (format nil "(~A) as ~A" text (if (type-is-signed integer-type) "i64" "u64")))

(defun make-form-step (integer-type form &key left right)
  "One side of the form is the value x, given as NIL, and the other a constant with its spelling."
  (let* ((exact (form-exact form))
         (act (form-act form))
         (text (fill-form (form-text form)
                          (if left (first left) "x")
                          (if right (first right) "x")))
         (is-wrapping (can-wrap integer-type
                                (and exact
                                     (lambda (value)
                                       (funcall exact
                                                (if left (second left) value)
                                                (if right (second right) value)))))))
    (make-step-of-constant
     :line (write-show-call integer-type
                            (if is-wrapping (widen-wrap integer-type text) text)
                            (form-text form))
     :act (lambda (value)
            (funcall act (if left (second left) value) (if right (second right) value))))))

(defun list-form-steps (integer-type number constant)
  "Each operator with the constant on its right, and with the held one on its left."
  (loop for form in (list-forms integer-type)
        append (list (make-form-step integer-type form
                                     :right (list (format nil "~D" constant) constant))
                     (make-form-step integer-type form
                                     :left (list (format nil "held_~D" number) constant)))))

(defun name-edge (integer-type mark constant)
  "The compiler refuses a comparison with a literal that every value answers alike."
  (cond ((and (member mark '("<" ">=") :test #'string=)
              (= constant (find-least integer-type)))
         "edge_1")
        ((and (member mark '("<=" ">") :test #'string=)
              (= constant (find-most integer-type)))
         "edge_2")))

(defun list-comparison-steps (integer-type constant)
  (loop for form in (list-comparisons)
        collect (let ((act (form-act form))
                      (mark (form-text form)))
                  (make-step-of-constant
                   :line (format nil "    Show::truth(out, x ~A ~A)"
                                 mark
                                 (or (name-edge integer-type mark constant) constant))
                   :act (lambda (value) (funcall act value constant))))))

(defun make-shown-step (integer-type mark constant act)
  (make-step-of-constant
   :line (format nil "    Show::~A(out, x ~A ~D)" (name-printer integer-type) mark constant)
   :act (lambda (value) (funcall act value constant))))

(defun list-division-steps (integer-type constant)
  "Division, remainder and shifts, where the constant allows them."
  (append
   (unless (member constant '(0 -1))
     (list (make-shown-step integer-type "/" constant #'divide-toward-zero)))
   (unless (zerop constant)
     (list (make-shown-step integer-type "%" constant #'find-remainder)))
   (when (< 0 constant (type-bits integer-type))
     (list (make-shown-step integer-type "<<" constant
                            (lambda (value places)
                              (wrap-value (ash value places) integer-type)))
           (make-shown-step integer-type ">>" constant
                            (lambda (value places)
                              (ash value (- places))))))))

(defun list-steps (integer-type number constant)
  (append (list-form-steps integer-type number constant)
          (list-comparison-steps integer-type constant)
          (list-division-steps integer-type constant)))

(defun write-constant-function (integer-type number constant steps)
  (format nil "held_~D: ~A = ~D

by_~D(change out: Stdout, x: ~A) = none {
~{~A~^~%~}
    Show::line(out)
}
"
          number
          (type-name integer-type)
          constant
          number
          (type-name integer-type)
          (mapcar #'step-of-constant-line steps)))

(defun write-constant-row (steps value)
  (format nil "~{~A ~}"
          (loop for step in steps
                collect (funcall (step-of-constant-act step) value))))

(defun write-constant-source (integer-type edges all-steps constants)
  (let ((functions (loop for constant in constants
                         for steps in all-steps
                         for number from 0
                         collect (write-constant-function integer-type number constant steps)))
        (body (format nil "        for x in values {
~{            by_~D(out, x)~^~%~}
        }
"
                      (loop for number below (length constants)
                            collect number))))
    (format nil "~{~A~^~%~}~%~A~%~%edge_1: ~A = ~D~%~%edge_2: ~A = ~D"
            functions
            (write-main (length edges) integer-type body)
            (type-name integer-type)
            (find-least integer-type)
            (type-name integer-type)
            (find-most integer-type))))

(defun write-constants (programs integer-type)
  (let* ((edges (list-edges integer-type))
         (constants (list-constants integer-type))
         (all-steps (loop for constant in constants
                          for number from 0
                          collect (list-steps integer-type number constant))))
    (save-program programs (format nil "constants_~A" (type-name integer-type))
                  :source (write-constant-source integer-type edges all-steps constants)
                  :arguments edges
                  :rows (loop for value in edges
                              append (loop for steps in all-steps
                                           collect (write-constant-row steps value))))))
