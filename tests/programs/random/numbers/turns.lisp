;;;; Random rotations, tests of bits and comparisons at the ends of a word, against a model.

(defpackage :turns
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines)
  (:export #:*targets* #:write-program))

(in-package :turns)

(defparameter *targets*
  #("LinuxX86_64" "LinuxArm64" "LinuxX86_64" "LinuxRISCV64"
    "LinuxX86_64" "LinuxThumb" "LinuxX86_64" "LinuxRISCV32"))

(defparameter *routine-count* 4)

(defparameter *calls-of-each* 6)

(defparameter *largest* (find-most "u64"))

(defparameter *edges*
  (list 0 1 127 128 255 256 #x7FFF #x8000 #xFFFF #x10000 #x7FFFFFFF #x80000000 #xFFFFFFFF
        (ash 1 32) (ash 1 63) *largest* (1- *largest*) #xFFFFFFFF80000000 #xFFFFFFFF7FFFFFFF))

(defparameter *comparison-signs* '("<" "<=" ">" "==" "!=" ">="))

(defstruct writer
  source
  routine
  (values (make-array 16 :adjustable t :fill-pointer 0)))

(defun print-number (number)
  (if (minusp number)
      (format nil "(~d)" number)
      (format nil "~d" number)))

(defun make-fixed (number)
  (make-expression :text (print-number number)
                   :work (constantly number)))

(defun add-part (writer type expression)
  (let* ((routine (writer-routine writer))
         (value (make-value :name (format nil "part~d" (count-steps routine)) :type type)))
    (add-step routine value expression)
    (vector-push-extend value (writer-values writer))

    value))

(defun cast-expression (expression given wanted)
  (if (string= given wanted)
      expression
      (make-expression :text (format nil "wrap(~a, ~a)" (expression-text expression) wanted)
                       :work (lambda (state) (cut-number (work-out expression state) wanted)))))

(defun pick-expression (writer type)
  "A value of the type, through up to two casts."
  (let* ((source (writer-source writer))
         (value (choose source (writer-values writer)))
         (expression (read-value value))
         (given (value-type value)))
    (when (is-chosen source 0.3d0)
      (let ((middle (choose source *type-names*)))
        (setf expression (cast-expression expression given middle))
        (setf given middle)))

    (cast-expression expression given type)))

(defun shift-up (value distance)
  (let ((expression (read-value value))
        (type (value-type value)))
    (make-expression :text (format nil "(~a << ~d)" (value-name value) distance)
                     :work (lambda (state)
                             (cut-number (ash (work-out expression state) distance) type)))))

(defun shift-down (value distance)
  (let ((expression (read-value value)))
    (make-expression :text (format nil "(~a >> ~d)" (value-name value) distance)
                     :work (lambda (state) (ash (work-out expression state) (- distance))))))

(defun combine (sign one two type)
  "Two expressions with an operator between them, cut to the type."
  (make-expression :text (format nil "~a ~a ~a" (expression-text one) sign (expression-text two))
                   :work (lambda (state)
                           (cut-number (apply-operator sign
                                                       (work-out one state)
                                                       (work-out two state))
                                       type))))

(defun add-turn (writer)
  "Two shifts, joined. They often move one value, by distances that fill its width."
  (let* ((source (writer-source writer))
         (type (choose-one-of source "u32" "u32" "u64" "u64" "u16" "u8"))
         (width (find-width type))
         (first-value (add-part writer type (pick-expression writer type)))
         (other-value (if (is-chosen source 0.15d0)
                          (add-part writer type (pick-expression writer type))
                          first-value))
         (distance (draw-range source 1 width))
         (rest (- width distance))
         (way-back (choose-one-of source rest rest rest distance (draw-range source 1 width)))
         (sign (choose-one-of source "|" "|" "^" "+%"))
         (up (shift-up first-value distance))
         (down (shift-down other-value way-back)))
    (when (is-chosen source 0.2d0)
      (setf up (read-value (add-part writer type (choose-one-of source up down)))))

    (destructuring-bind (one two) (choose-one-of source (list up down) (list down up))
      (add-part writer type (combine sign one two type)))))

(defun compare-expressions (sign one two)
  (make-expression :text (format nil "~a ~a ~a" (expression-text one) sign (expression-text two))
                   :work (lambda (state)
                           (compare-numbers sign (work-out one state) (work-out two state)))))

(defun choose-by-test (writer test)
  "The test picks one of two numbers, or of two values."
  (let* ((source (writer-source writer))
         (type (choose-one-of source "u32" "u64" "i64"))
         (is-number (is-chosen source 0.5d0))
         (yes (if is-number (make-fixed 1) (pick-expression writer type)))
         (no (if is-number (make-fixed 0) (pick-expression writer type))))
    (add-part writer
              type
              (make-expression
               :text (format nil "when ~a {~%    true -> ~a~%    false -> ~a~%}"
                             (expression-text test)
                             (expression-text yes)
                             (expression-text no))
               :work (lambda (state) (work-out (if (work-out test state) yes no) state))))))

(defun choose-edge-sign (source edge type sign)
  "The build refuses a test that is always true, so the ends of a type take only == and !=."
  (if (or (= edge (find-most type)) (= edge (find-least type)))
      (choose-one-of source "==" "!=")
      sign))

(defun compare-with-edge (writer type sign)
  "A value that may hold all of its type beside a number at the end of a word."
  (let* ((source (writer-source writer))
         (wide-value (second (routine-parameters (writer-routine writer))))
         (one (cast-expression (read-value wide-value) "u64" type))
         (edge (cut-number (choose source *edges*) type)))
    (compare-expressions (choose-edge-sign source edge type sign) one (make-fixed edge))))

(defun compare-two-values (writer type sign)
  (let* ((one (pick-expression writer type))
         (two (pick-expression writer type)))
    (compare-expressions sign one two)))

(defun add-comparison (writer)
  (let* ((source (writer-source writer))
         (type (choose source (append '("u32" "u64" "u64" "i32" "i64" "i64") *type-names*)))
         (sign (choose source *comparison-signs*)))
    (choose-by-test writer
                    (if (is-chosen source 0.4d0)
                        (compare-with-edge writer type sign)
                        (compare-two-values writer type sign)))))

(defun test-by-mask (expression place)
  (make-expression :text (format nil "(~a & ~d) != 0" (expression-text expression) (ash 1 place))
                   :work (lambda (state) (logbitp place (work-out expression state)))))

(defun test-by-shift (expression place)
  (make-expression :text (format nil "((~a >> ~d) & 1) == 1" (expression-text expression) place)
                   :work (lambda (state) (logbitp place (work-out expression state)))))

(defun add-bit-test (writer)
  (let* ((source (writer-source writer))
         (type (choose source *type-names*))
         (expression (pick-expression writer type))
         (place (draw-below source (1- (find-width type)))))
    (choose-by-test writer
                    (if (is-chosen source 0.5d0)
                        (test-by-mask expression place)
                        (test-by-shift expression place)))))

(defun multiply-before-widening (expression factor given wanted)
  (make-expression :text (format nil "(((~a *% ~d) as ~a) as ~a)"
                                 (expression-text expression) factor given wanted)
                   :work (lambda (state)
                           (cut-number (* (work-out expression state) factor) given))))

(defun multiply-after-widening (expression factor wanted)
  (make-expression :text (format nil "((~a as ~a) * ~d)"
                                 (expression-text expression) wanted factor)
                   :work (lambda (state) (* (work-out expression state) factor))))

(defun add-scaled-sum (writer)
  "An exact sum with a small multiple, which may have gone around before it was widened."
  (let* ((source (writer-source writer))
         (given (choose-one-of source "u8" "u16" "u16" "u32"))
         (wanted (if (string= given "u32") "u64" (choose-one-of source "u32" "u64")))
         (factor (choose-one-of source 2 4 8 16))
         (product (pick-expression writer given))
         (other (pick-expression writer given))
         (multiple (if (is-chosen source 0.5d0)
                       (multiply-before-widening product factor given wanted)
                       (multiply-after-widening product factor wanted))))
    (when (is-chosen source 0.4d0)
      (setf multiple (read-value (add-part writer wanted multiple))))

    (add-part writer
              wanted
              (make-expression
               :text (format nil "(~a as ~a) + ~a"
                             (expression-text other) wanted (expression-text multiple))
               :work (lambda (state) (+ (work-out other state) (work-out multiple state)))))))

(defun add-mix (writer)
  (let* ((source (writer-source writer))
         (type (choose source *type-names*))
         (one (pick-expression writer type))
         (two (pick-expression writer type))
         (sign (choose source *operator-signs*)))
    (add-part writer type (combine sign one two type))))

(defparameter *makers* '(add-turn add-comparison add-bit-test add-mix add-scaled-sum))

(defparameter *maker-weights* '(35 40 12 15 15))

(defun add-random-step (writer)
  (funcall (first (choose-many (writer-source writer) *makers* 1 *maker-weights*)) writer))

(defun print-total (values)
  "The lines at the end of a routine, which let each value count."
  (append (list "var total: u64 = 7")
          (loop for value across values
                collect (format nil "total = ((total << 7) | (total >> 57)) ^ wrap(~a, u64)"
                                (value-name value)))
          (list "total")))

(defun work-out-total (values state)
  (let ((total 7))
    (loop for value across values
          for turned = (logior (cut-number (ash total 7) "u64") (ash total -57))
          do (setf total (logxor turned
                                 (cut-number (read-name state (value-name value)) "u64"))))

    total))

(defun choose-parameters (source)
  (loop for type in (append '("u32" "u64" "i32") (choose-many source *type-names* 2))
        for index from 0
        collect (make-value :name (format nil "given~d" index) :type type)))

(defun write-routine (source name)
  (let* ((routine (make-routine :name name :parameters (choose-parameters source)))
         (writer (make-writer :source source :routine routine))
         (values (writer-values writer)))
    (dolist (value (routine-parameters routine))
      (vector-push-extend value values))

    (loop repeat (choose-one-of source 6 12 20)
          do (add-random-step writer))

    (setf (routine-ending routine) (print-total values))
    (setf (routine-finish routine) (lambda (state) (work-out-total values state)))

    routine))

(defun choose-number (source)
  (let* ((narrow (draw-bits source 32))
         (wide (draw-bits source 64)))
    (choose source (append *edges* (list narrow wide)))))

(defun choose-calls (source routines)
  (loop for routine in routines
        append (loop repeat *calls-of-each*
                     collect (make-call :routine routine
                                        :numbers (loop for nil in (routine-parameters routine)
                                                       collect (choose-number source))))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "turns ~d" seed)))
         (proof (choose-one-of source "Errors" "Errors" "Flow"))
         (routines (loop for index below *routine-count*
                         collect (write-routine source (format nil "turn~d" index))))
         (calls (choose-calls source routines)))
    (make-program :text (format nil "zero: atomic u32 = 0~%~%~{~a~}~a"
                                (mapcar #'print-routine routines)
                                (print-main calls))
                  :wanted (list-results calls)
                  :proof proof)))
