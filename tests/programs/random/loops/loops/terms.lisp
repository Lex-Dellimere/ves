;;;; Numbers that random loop programs make from parameters, as text in Ves and as work on them.

(defpackage :loops-terms
  (:use :cl :ves-base :ves-base/seeded-random :more-random)
  (:export #:find-top #:parameter #:parameter-name #:parameter-type #:draw-parameters
           #:term #:make-term #:term-text #:term-work #:work-term #:fixed #:named
           #:writer #:make-writer #:writer-source #:writer-is-chain #:writer-before
           #:writer-most #:writer-rounds #:writer-calls #:take-name #:add-before
           #:draw-count #:list-numbers #:draw-number #:draw-start))

(in-package :loops-terms)

(defparameter *tops*
  '(("usize" . #xFFFFFFFF) ("u32" . #xFFFFFFFF) ("u16" . 65535) ("u8" . 255))
  "The largest number of each type that a parameter counts with. A usize of the board has 32 bits.")

(defparameter *lowest-level* 20)

(defparameter *highest-level* 3000)

(defparameter *signs*
  (list (cons "<" #'<) (cons "<=" #'<=) (cons ">" #'>) (cons ">=" #'>=)))

(defstruct term
  "The work gets the numbers that the function was called with, each as a cons behind its name."
  text
  work)

(defstruct parameter
  name
  type)

(defstruct writer
  "A program while it is drawn. A chain calls one loop through one road, so no step has slack.
The lines before a loop or a call stand last first. Most and calls stand in their order."
  source
  is-chain
  (name-count 0)
  (before '())
  (most '())
  (rounds 0)
  (calls '()))

(defun find-top (type)
  "NIL for a type that no number is made of."
  (cdr (assoc type *tops* :test #'string=)))

(defun work-term (term given)
  (values (funcall (term-work term) given)))

(defun find-given (given name)
  (cdr (assoc name given :test #'string=)))

(defun fixed (number)
  (make-term :text (format nil "~d" number) :work (constantly number)))

(defun named (name)
  (make-term :text name :work (lambda (given) (find-given given name))))

(defun take-name (writer word)
  (format nil "~a~d" word (incf (writer-name-count writer))))

(defun add-before (writer &rest lines)
  (setf (writer-before writer) (revappend lines (writer-before writer))))

(defun draw-count (writer counts)
  "A chain has one of everything."
  (if (writer-is-chain writer)
      1
      (choose (writer-source writer) counts)))

(defun draw-parameters (writer)
  (let* ((source (writer-source writer))
         (count (choose source '(1 2 2 3)))
         (made (loop for index below count
                     collect (make-parameter
                              :name (format nil "n~d" index)
                              :type (choose source '("usize" "u32" "u32" "u16" "u8"))))))
    (when (and (is-chosen source 0.35d0) (not (writer-is-chain writer)))
      (setf made (append made (list (make-parameter :name "list" :type "[u32; ..5000]")))))

    (when (is-chosen source 0.2d0)
      (let ((type (choose source '("u64" "bool"))))
        (setf made (append made (list (make-parameter :name "spare" :type type))))))

    (shuffle source made)))

(defun list-numbers (parameters &optional type)
  "The names of the parameters that hold a number, or those of one type."
  (loop for parameter in parameters
        for own-type = (parameter-type parameter)
        when (and (find-top own-type) (or (null type) (string= type own-type)))
          collect (parameter-name parameter)))

(defun find-type (parameters name)
  (parameter-type (find name parameters :key #'parameter-name :test #'string=)))

(defun change-one (text name change)
  (make-term :text text
             :work (lambda (given) (values (funcall change (find-given given name))))))

(defun join-two (text one two join)
  (make-term :text text
             :work (lambda (given)
                     (funcall join (find-given given one) (find-given given two)))))

(defun list-bit-forms (name other mask part)
  (list (change-one (format nil "(~a & ~d)" name mask) name
                    (lambda (number) (logand number mask)))
        (change-one (format nil "(~a % ~d)" name part) name (lambda (number) (mod number part)))
        (join-two (format nil "((~a & 31) + (~a & 15))" name other) name other
                  (lambda (one two) (+ (logand one 31) (logand two 15))))))

(defun list-forms (name other by top least mask part)
  "The ways to make a number. The plain name comes three times, and the last way is a sum."
  (destructuring-bind (mask-form part-form sum-form) (list-bit-forms name other mask part)
    (list (named name)
          (named name)
          (named name)
          (change-one (format nil "(~a / ~d)" name (1+ by)) name
                      (lambda (number) (floor number (1+ by))))
          (change-one (format nil "(~a >> ~d)" name (mod by 4)) name
                      (lambda (number) (ash number (- (mod by 4)))))
          (change-one (format nil "min([~a, ~d])" name least) name
                      (lambda (number) (min number least)))
          (join-two (format nil "max([~a, ~a])" name other) name other #'max)
          mask-form
          part-form
          (change-one (format nil "(~a -| ~d)" name by) name
                      (lambda (number) (max 0 (- number by))))
          (change-one (format nil "(~a +| ~d)" name by) name
                      (lambda (number) (min top (+ number by))))
          sum-form)))

(defun make-level-term (name)
  (change-one (format nil "clamp(~a, Level)" name) name
              (lambda (number) (max *lowest-level* (min *highest-level* number)))))

(defun draw-formula (writer parameters name type)
  "A term and its type."
  (let* ((source (writer-source writer))
         (others (remove name (list-numbers parameters type) :test #'string=))
         (other (choose source (or others (list name))))
         (by (choose source '(1 2 3 5 9)))
         (least (choose source '(9 40 77)))
         (mask (choose source '(15 31 63)))
         (part (choose source '(7 17 50)))
         (forms (list-forms name other by (find-top type) least mask part)))
    (if (is-chosen source 0.15d0)
        (values (make-level-term name) "u16")
        (values (choose source forms) type))))

(defun draw-number (writer parameters)
  "A number made from the parameters: its term and its type."
  (let* ((source (writer-source writer))
         (name (choose source (list-numbers parameters)))
         (type (find-type parameters name)))
    (if (is-chosen source 0.35d0)
        (values (draw-choice writer parameters name type) type)
        (draw-formula writer parameters name type))))

(defun list-row-terms (name other limit type)
  (let ((terms (list (named name)
                     (named name)
                     (named other)
                     (fixed limit)
                     (change-one (format nil "~a & 31" name) name
                                 (lambda (number) (logand number 31))))))
    (unless (string= type "u8")
      (setf terms (append terms (list (change-one (format nil "wrap(~a, u8)" name) name
                                                  (lambda (number) (logand number 255)))))))

    terms))

(defun is-digits (text)
  (every #'digit-char-p text))

(defun has-text (term text)
  (string= (term-text term) text))

(defstruct rows
  "A when over a comparison of two terms, with the term of each answer."
  left
  right
  sign
  yes
  no)

(defun draw-rows (source terms)
  (let* ((left (choose source (remove-if #'is-digits terms :key #'term-text)))
         (right (choose source (remove (term-text left) terms :key #'term-text :test #'string=)))
         (answers (choose source (list (cons left right) (cons right left))))
         (yes (car answers))
         (no (cdr answers)))
    (when (is-chosen source 0.4d0)
      (setf yes (choose source terms))
      (setf no (choose source terms)))

    (make-rows :left left
               :right right
               :sign (choose source (mapcar #'car *signs*))
               :yes yes
               :no no)))

(defun in-brackets (text)
  (if (find #\Space text)
      (format nil "(~a)" text)
      text))

(defun work-rows (rows given)
  (let ((test (cdr (assoc (rows-sign rows) *signs* :test #'string=))))
    (work-term (if (funcall test
                            (work-term (rows-left rows) given)
                            (work-term (rows-right rows) given))
                   (rows-yes rows)
                   (rows-no rows))
               given)))

(defun add-rows (writer made type rows)
  (add-before writer
              (format nil "~a: ~a = when ~a ~a ~a {"
                      made type
                      (in-brackets (term-text (rows-left rows)))
                      (rows-sign rows)
                      (in-brackets (term-text (rows-right rows))))
              (format nil "    true -> ~a" (term-text (rows-yes rows)))
              (format nil "    false -> ~a" (term-text (rows-no rows)))
              "}"))

(defun draw-choice (writer parameters name type)
  "A when over a comparison, whose rows may give the smaller, the larger or another number."
  (let* ((source (writer-source writer))
         (top (find-top type))
         (made (take-name writer "x"))
         (other (choose source (list-numbers parameters type)))
         (more (choose source (list 3 100 (- top 2) (floor top 2))))
         (limit (choose source '(5 40 200)))
         (total (change-one (format nil "~a_sum" made) name
                            (lambda (number) (logand (+ number more) top))))
         (terms (list-row-terms name other limit type)))
    (when (is-chosen source 0.35d0)
      (setf terms (append terms (list total total total total))))

    (let ((rows (draw-rows source terms)))
      (when (some (lambda (term) (has-text term (term-text total)))
                  (list (rows-left rows) (rows-right rows) (rows-yes rows) (rows-no rows)))
        (add-before writer (format nil "~a: ~a = ~a +% ~d" (term-text total) type name more)))

      (add-rows writer made type rows)

      (make-term :text made :work (lambda (given) (work-rows rows given))))))

(defun draw-start-by-bit (writer parameters)
  (let* ((source (writer-source writer))
         (made (take-name writer "start"))
         (name (first (list-numbers parameters)))
         (ends (choose source '((0 . 3) (3 . 0) (10 . 1) (1 . 0) (0 . 40))))
         (low (car ends))
         (high (cdr ends))
         (bit (choose source '(1 2 4))))
    (add-before writer
                (format nil "~a: u32 = when ~a & ~d {" made name bit)
                (format nil "    0 -> ~d" low)
                (format nil "    _ -> ~d" high)
                "}")

    (make-term :text made
               :work (lambda (given)
                       (if (zerop (logand (find-given given name) bit))
                           low
                           high)))))

(defun draw-start (writer parameters)
  "The first number of a range."
  (let* ((source (writer-source writer))
         (way (draw-fraction source)))
    (cond ((< way 0.15d0) (named (choose source (list-numbers parameters))))
          ((< way 0.35d0) (draw-start-by-bit writer parameters))
          (t (fixed (choose source '(0 0 1 3)))))))
