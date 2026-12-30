;;;; Random loops over lists of every width, against a model.

(defpackage :walks
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :shared-choices :walks-model
        :walks-numbers :walks-steps)
  (:export #:*targets* #:write-program))

(in-package :walks)

(defparameter *targets*
  #("LinuxRISCV32" "LinuxX86_64" "LinuxArm64" "LinuxRISCV64" "LinuxThumb" "LinuxX86_64"
    "LinuxArm64" "LinuxCortexM0"))

(defparameter *function-count* 5)

(defparameter *call-count* 3)

(defparameter *first-numbers*
  (list 0 1 3 7 12 40 1000 #xFFFFFFFF))

(defparameter *second-numbers*
  (list 0 2 5 11 77 #x80000000))

;; Each held name has its type in held and its first number in starts.
(defstruct walk-function
  name
  held
  starts
  side-name
  changed-names
  statements)

(defstruct walk-call
  walk-function
  first-number
  second-number)

(defun draw-held (source namer)
  (loop repeat (choose-one-of source 1 2 3)
        collect (cons (funcall namer "held") (choose source *type-names*))))

(defun draw-starts (source held)
  (loop for (name) in held
        collect (cons name (draw-below source 4))))

(defun draw-loops (source writer held)
  (let ((scope (make-scope :names (append held
                                          '(("n" . "u32") ("m" . "u32") ("total" . "u64"))))))
    (loop repeat (choose-one-of source 1 1 2)
          collect (make-loop-statement writer scope 0))))

(defun make-held-totals (held)
  "Each held name counts in the total at the end."
  (loop for (name . type) in held
        collect (make-total-statement (convert-expression (read-named name) type "u64") 31)))

(defun write-walk-function (source name list-size)
  (let* ((namer (make-namer))
         (held (draw-held source namer))
         (starts (draw-starts source held))
         (side-name (funcall namer "side"))
         (writer (make-writer :source source
                              :list-size list-size
                              :namer namer
                              :held held
                              :side-name side-name))
         (loops (draw-loops source writer held)))
    (make-walk-function :name name
                        :held held
                        :starts starts
                        :side-name side-name
                        :changed-names (writer-changed-names writer)
                        :statements (append loops (make-held-totals held)))))

(defun print-held-lines (walk-function)
  (loop with changed-names = (walk-function-changed-names walk-function)
        for (name . type) in (walk-function-held walk-function)
        for (nil . start) in (walk-function-starts walk-function)
        for word = (if (member name changed-names :test #'string=) "var " "")
        collect (format nil "~a~a: ~a = ~d" word name type start)))

(defun print-walk-function (walk-function)
  (let ((side-name (walk-function-side-name walk-function)))
    (print-block
     (format nil "~a(change box: Box, n: u32, m: u32) = u64" (walk-function-name walk-function))
     (append (list "var total: u64 = n"
                   (format nil "~a: usize = wrap(m, usize) % 4" side-name))
             (print-held-lines walk-function)
             (loop for statement in (walk-function-statements walk-function)
                   append (statement-lines statement))
             (list (format nil "_ = ~a" side-name) "total")))))

(defun make-state (walk-function contents first-number second-number)
  (let ((state (make-hash-table :test #'equal)))
    (loop for (name . number) in (walk-function-starts walk-function)
          do (setf (gethash name state) number))

    (setf (gethash "box" state) contents)
    (setf (gethash "n" state) first-number)
    (setf (gethash "m" state) second-number)
    (setf (gethash "total" state) first-number)
    (setf (gethash (walk-function-side-name walk-function) state) (mod second-number 4))

    state))

(defun work-out-call (call contents)
  (let* ((walk-function (walk-call-walk-function call))
         (state (make-state walk-function
                            contents
                            (walk-call-first-number call)
                            (walk-call-second-number call))))
    (catch :ret
      (run-statements (walk-function-statements walk-function) state)
      (read-name state "total"))))

(defun draw-calls (source functions)
  (loop for walk-function in functions
        append (loop repeat *call-count*
                     collect (make-walk-call
                              :walk-function walk-function
                              :first-number (choose source *first-numbers*)
                              :second-number (choose source *second-numbers*)))))

(defun print-call-lines (call index)
  (print-logged-call index
                     (format nil "~a(box, z +% ~d, z +% ~d)"
                             (walk-function-name (walk-call-walk-function call))
                             (walk-call-first-number call)
                             (walk-call-second-number call))))

(defun print-reactor-lines (calls list-size pad)
  (append (list "z = Atomic::read(zero)")
          (print-record-filling list-size pad)
          (loop for call in calls
                for index from 0
                append (print-call-lines call index))
          (list "last = digest(box)" "Log::info(\"box {last}\")")))

(defun print-text (functions calls list-size pad)
  (print-program-text (append (list (print-record-types list-size pad)
                                    *spread-function*
                                    (print-digest-function))
                              (mapcar #'print-walk-function functions))
                      (print-reactor-lines calls list-size pad)))

(defun list-wanted (calls list-size)
  "The calls share one record, so each sees what the ones before it wrote."
  (let* ((contents (fill-contents list-size))
         (lines (loop for call in calls
                      for index from 0
                      collect (format nil "~d ~d" index (work-out-call call contents)))))
    (append lines (list (format nil "box ~d" (digest-contents contents))))))

(defun write-program (seed)
  (let* ((source (make-chance (format nil "walks ~d" seed)))
         (list-size (choose-one-of source 40 40 300))
         (proof (choose-one-of source "Errors" "Errors" "Flow"))
         (pad (choose-one-of source 0 0 1000 1700 2000 2040))
         (functions (loop for index below *function-count*
                          for name = (format nil "walk~d" index)
                          collect (write-walk-function source name list-size)))
         (calls (draw-calls source functions)))
    (make-program :text (print-text functions calls list-size pad)
                  :wanted (list-wanted calls list-size)
                  :proof proof)))
