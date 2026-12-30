;;;; Random functions with more values than the processor has registers, against a model.

(defpackage :pressure
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines)
  (:export #:*targets* #:write-program))

(in-package :pressure)

(defparameter *targets* #("LinuxThumb" "LinuxThumb" "LinuxThumb" "LinuxRISCV32"))

(defparameter *routine-count* 3)

(defparameter *calls-of-each* 4)

(defparameter *samples*
  (list 0 1 (find-most "u64") #xFFFFFFFF #x80000000 #x7FFFFFFF
        (ash 1 63) (1- (ash 1 63)) #xFFFFFFFF00000001))

(defparameter *spread-factor* #x9E3779B97F4A7C15)

;; They have a loop and many callers, so the build keeps the calls.
(defparameter *helpers*
  (format nil "spread(wide: u64, narrow: u32) = u64 {
    var held: u64 = wide

    for _ in 0..(narrow & 3) {
        held = (held *% ~d) ^ (held >> 29)
    }

    held +% narrow
}

fold(narrow: u32, wide: u64) = u32 {
    var held: u32 = narrow

    for at in 0..(narrow & 3) {
        held = (held *% 31) ^ wrap(wide >> (at * 9), u32)
    }

    held +% wrap(wide >> 32, u32)
}

" *spread-factor*))

(defstruct writer
  source
  routine
  most-unread
  (unread '()))

(defun work-out-spread (wide narrow)
  "What spread in the helpers gives."
  (let ((held wide))
    (loop repeat (1+ (logand narrow 3))
          do (setf held (logxor (cut-number (* held *spread-factor*) "u64") (ash held -29))))

    (cut-number (+ held narrow) "u64")))

(defun work-out-fold (narrow wide)
  "What fold in the helpers gives."
  (let ((held narrow))
    (loop for index from 0 to (logand narrow 3)
          do (setf held (logxor (cut-number (* held 31) "u32")
                                (cut-number (ash wide (* index -9)) "u32"))))

    (cut-number (+ held (ash wide -32)) "u32")))

(defun convert-value (value type)
  (let ((expression (read-value value)))
    (if (string= (value-type value) type)
        expression
        (make-expression :text (format nil "wrap(~a, ~a)" (value-name value) type)
                         :work (lambda (state) (cut-number (work-out expression state) type))))))

(defun choose-parameter (writer)
  (choose (writer-source writer) (routine-parameters (writer-routine writer))))

(defun add-result (writer type expression)
  (let* ((routine (writer-routine writer))
         (value (make-value :name (format nil "v~d" (count-steps routine)) :type type)))
    (add-step routine value expression)
    (setf (writer-unread writer) (append (writer-unread writer) (list value)))

    value))

(defun mark-read (writer value)
  (setf (writer-unread writer) (remove value (writer-unread writer))))

(defun take-first (items count)
  (subseq items 0 (min count (length items))))

(defun take-value (writer type)
  "A value for its last reader. Some are read again later."
  (let* ((source (writer-source writer))
         (fitting (remove type (writer-unread writer) :key #'value-type :test-not #'string=)))
    (unless fitting
      (return-from take-value (convert-value (choose-parameter writer) type)))

    (let* ((oldest (if (is-chosen source 0.6d0) (take-first fitting 4) fitting))
           (value (choose source oldest)))
      (when (> (draw-fraction source) 0.18d0)
        (mark-read writer value))

      (convert-value value type))))

(defun combine (sign one two type)
  (make-expression :text (format nil "~a ~a ~a" (expression-text one) sign (expression-text two))
                   :work (lambda (state)
                           (cut-number (apply-operator sign
                                                       (work-out one state)
                                                       (work-out two state))
                                       type))))

(defun shift-sum-up (sum distance type)
  (make-expression :text (format nil "(~a) << ~d" (expression-text sum) distance)
                   :work (lambda (state) (cut-number (ash (work-out sum state) distance) type))))

(defun add-number (sum number type)
  (make-expression :text (format nil "(~a) +% ~d" (expression-text sum) number)
                   :work (lambda (state) (cut-number (+ (work-out sum state) number) type))))

(defun add-early-value (writer)
  "A value out of the parameters, which nothing above has to wait for."
  (let* ((source (writer-source writer))
         (type (choose-one-of source "u32" "u32" "u32" "u64" "i32"))
         (one (convert-value (choose-parameter writer) type))
         (two (convert-value (choose-parameter writer) type))
         (sum (combine (choose-one-of source "+%" "-%" "^" "&" "|") one two type)))
    (add-result writer
                type
                (if (is-chosen source 0.4d0)
                    (shift-sum-up sum (choose-one-of source 1 3 7 13 31) type)
                    (add-number sum
                                (choose-one-of source 1 5 255 4097 65535 123456789)
                                type)))))

(defun read-low-half (value)
  (let ((expression (read-value value)))
    (make-expression :text (format nil "wrap(~a, u32)" (value-name value))
                     :work (lambda (state) (cut-number (work-out expression state) "u32")))))

(defun read-high-half (value)
  (let ((expression (read-value value)))
    (make-expression :text (format nil "wrap(~a >> 32, u32)" (value-name value))
                     :work (lambda (state) (ash (work-out expression state) -32)))))

(defun add-wide-sum (writer)
  "A sum of 64 bits whose high half meets a value of 32 bits from above."
  (let* ((source (writer-source writer))
         (one (take-value writer "u64"))
         (two (take-value writer "u64"))
         (other (take-value writer "u32"))
         (sum (combine (choose-one-of source "+%" "+%" "-%") one two "u64"))
         (wide (add-result writer "u64" sum))
         (high (read-high-half wide))
         (sides (choose-one-of source (list high other) (list other high)))
         (sign (choose-one-of source "^" "+%" "|" "&" "-%"))
         (parts (list (read-low-half wide)
                      (combine sign (first sides) (second sides) "u32"))))
    (if (is-chosen source 0.7d0)
        (mark-read writer wide)
        (pop parts))

    (when (is-chosen source 0.5d0)
      (setf parts (reverse parts)))

    (dolist (part parts)
      (add-result writer "u32" part))))

(defun call-spread (wide narrow)
  (make-expression :text (format nil "spread(~a, ~a)"
                                 (expression-text wide)
                                 (expression-text narrow))
                   :work (lambda (state)
                           (work-out-spread (work-out wide state) (work-out narrow state)))))

(defun call-fold (narrow wide)
  (make-expression :text (format nil "fold(~a, ~a)" (expression-text narrow) (expression-text wide))
                   :work (lambda (state)
                           (work-out-fold (work-out narrow state) (work-out wide state)))))

(defun add-calls (writer)
  "A call whose wide result goes into the next call beside a value from above."
  (let* ((wide (take-value writer "u64"))
         (one (take-value writer "u32"))
         (two (take-value writer "u32"))
         (inner (call-spread wide one)))
    (if (is-chosen (writer-source writer) 0.5d0)
        (add-result writer "u64" (call-spread inner two))
        (add-result writer "u32" (call-fold two inner)))))

(defun add-quotients (writer)
  "Two divisions of 64 bits, which a processor of 32 bits works out by calls."
  (let* ((wide (take-value writer "u64"))
         (one (take-value writer "u64"))
         (two (take-value writer "u64")))
    (add-result writer
                "u64"
                (make-expression
                 :text (format nil "((~a / (~a | 1)) / (~a | 1))"
                               (expression-text wide) (expression-text one) (expression-text two))
                 :work (lambda (state)
                         (floor (floor (work-out wide state) (logior (work-out one state) 1))
                                (logior (work-out two state) 1)))))))

(defun shift-down (expression distance)
  (make-expression :text (format nil "(~a >> ~d)" (expression-text expression) distance)
                   :work (lambda (state) (ash (work-out expression state) (- distance)))))

(defun add-shifted (writer type one two)
  (let* ((source (writer-source writer))
         (shifted (shift-down one (choose-one-of source 1 5 17 31)))
         (sign (choose source *operator-signs*)))
    (add-result writer type (combine sign shifted two type))))

(defun add-choice (writer type one two)
  "A comparison, which writes the flags of the processor as a wide sum does."
  (let* ((yes (take-value writer type))
         (no (take-value writer type))
         (sign (choose-one-of (writer-source writer) "<" "<=" ">" "==")))
    (add-result writer
                type
                (make-expression
                 :text (format nil "when ~a ~a ~a {~%    true -> ~a~%    false -> ~a~%}"
                               (expression-text one) sign (expression-text two)
                               (expression-text yes) (expression-text no))
                 :work (lambda (state)
                         (if (compare-numbers sign (work-out one state) (work-out two state))
                             (work-out yes state)
                             (work-out no state)))))))

(defun add-held (writer type one two)
  "A sum or a difference that stops at the ends of its type."
  (let* ((sign (choose-one-of (writer-source writer) "+|" "-|"))
         (calculate (if (string= sign "+|") #'+ #'-)))
    (add-result writer
                type
                (make-expression
                 :text (format nil "~a ~a ~a" (expression-text one) sign (expression-text two))
                 :work (lambda (state)
                         (hold-number (funcall calculate
                                               (work-out one state)
                                               (work-out two state))
                                      type))))))

(defun add-plain (writer type one two)
  (let ((sign (choose (writer-source writer) *operator-signs*)))
    (add-result writer type (combine sign one two type))))

(defun find-wider-type (type)
  (cdr (assoc type '(("u32" . "u64") ("i32" . "i64")) :test #'string=)))

(defun add-product (writer type one two)
  (let ((wide (find-wider-type type)))
    (if wide
        (add-result writer
                    wide
                    (make-expression
                     :text (format nil "(~a as ~a) *% (~a as ~a)"
                                   (expression-text one) wide (expression-text two) wide)
                     :work (lambda (state)
                             (cut-number (* (work-out one state) (work-out two state)) wide))))
        (add-plain writer type one two))))

(defparameter *makers*
  '(add-wide-sum add-shifted add-choice add-held add-product add-plain add-calls add-quotients))

(defparameter *maker-weights* '(24 8 8 6 6 10 10 5))

(defun takes-own-values (maker)
  (member maker '(add-wide-sum add-calls add-quotients)))

(defun add-late-value (writer)
  (let* ((source (writer-source writer))
         (maker (first (choose-many source *makers* 1 *maker-weights*))))
    (if (takes-own-values maker)
        (funcall maker writer)
        (let* ((type (choose-one-of source "u32" "u32" "u64" "i32" "i64"))
               (one (take-value writer type))
               (two (take-value writer type)))
          (funcall maker writer type one two)))))

(defun add-random-step (writer)
  (if (and (< (length (writer-unread writer)) (writer-most-unread writer))
           (is-chosen (writer-source writer) 0.4d0))
      (add-early-value writer)
      (add-late-value writer)))

(defun turn-and-mix (one two distance type)
  (let ((way-back (- (find-width type) distance)))
    (make-expression :text (format nil "((~a << ~d) | (~a >> ~d)) ^ ~a"
                                   (expression-text one) distance
                                   (expression-text one) way-back
                                   (expression-text two))
                     :work (lambda (state)
                             (let ((number (work-out one state)))
                               (logxor (cut-number (logior (ash number distance)
                                                           (ash number (- way-back)))
                                                   type)
                                       (work-out two state)))))))

(defun join-two (writer)
  "Turns the oldest value and mixes it with the next, so that each value counts."
  (let* ((source (writer-source writer))
         (type (choose-one-of source "u32" "u64"))
         (one (convert-value (pop (writer-unread writer)) type))
         (two (convert-value (pop (writer-unread writer)) type))
         (distance (choose-one-of source 5 9 27)))
    (add-result writer type (turn-and-mix one two distance type))))

(defun choose-parameters (source)
  (loop for index below (choose-one-of source 3 4 6)
        collect (make-value :name (format nil "p~d" index)
                            :type (choose-one-of source "u32" "u32" "u64" "i32" "i64"))))

(defun finish-routine (routine last-value)
  (let ((name (value-name last-value)))
    (setf (routine-ending routine) (list (format nil "wrap(~a, u64)" name)))
    (setf (routine-finish routine)
          (lambda (state) (cut-number (read-name state name) "u64")))))

(defun write-routine (source name)
  (let* ((most-unread (choose-one-of source 8 12 16 22))
         (routine (make-routine :name name :parameters (choose-parameters source)))
         (writer (make-writer :source source :routine routine :most-unread most-unread)))
    (loop repeat most-unread
          do (add-early-value writer))

    (loop repeat (choose-one-of source 20 40 70)
          do (add-random-step writer))

    (loop while (rest (writer-unread writer))
          do (join-two writer))

    (finish-routine routine (first (writer-unread writer)))

    routine))

(defun choose-number (source)
  (let* ((narrow (draw-bits source 33))
         (wide (draw-bits source 64)))
    (choose source (append *samples* (list narrow wide)))))

(defun choose-calls (source routines)
  (loop for routine in routines
        append (loop repeat *calls-of-each*
                     collect (make-call :routine routine
                                        :numbers (loop for nil in (routine-parameters routine)
                                                       collect (choose-number source))))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "pressure ~d" seed)))
         (routines (loop for index below *routine-count*
                         collect (write-routine source (format nil "mix~d" index))))
         (calls (choose-calls source routines)))
    (make-program :text (format nil "zero: atomic u32 = 0~%~%~a~{~a~}~a"
                                *helpers*
                                (mapcar #'print-routine routines)
                                (print-main calls))
                  :wanted (list-results calls))))
