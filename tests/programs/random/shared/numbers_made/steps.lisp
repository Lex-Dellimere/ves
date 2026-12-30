;;;; Statements with records, choices and a Maybe, and calls that change a var.

(in-package :numbers-made)

;; A function with a change parameter: its name, the kinds of the two, and what it leaves.
(defstruct changer
  name
  kind
  other
  work)

(defun write-changed-by-call (maker)
  "A var that a call changes: its name, text and what it gives."
  (let* ((changer (pick maker (declared-changers (maker-declared maker))))
         (kind (changer-kind changer))
         (name (new-name maker "n"))
         (first-part (settle-part maker kind 1))
         (text (format nil "    var ~a: ~a = ~a~%"
                       name (number-kind-name kind) (part-text first-part)))
         (besides (loop repeat (pick maker '(1 1 2))
                        collect (let ((beside (settle-part maker (changer-other changer) 1)))
                                  (setf text (format nil "~a    ~a(~a, ~a)~%"
                                                     text
                                                     (changer-name changer)
                                                     name
                                                     (part-text beside)))
                                  beside))))
    (name-part maker name kind)

    (values name
            text
            (lambda (names)
              (let ((value (run-part first-part names)))
                (dolist (beside besides value)
                  (setf value (funcall (changer-work changer) value (run-part beside names)))))))))

;; A row of a when that reads a choice: the name that it binds and its body.
(defstruct reading
  case-name
  bound
  body)

(defun read-case (maker entry kind)
  (destructuring-bind (case-name . inner) entry
    (let* ((bound (new-name maker "held_"))
           (body (make-with-name maker bound inner (lambda () (settle-part maker kind 1)))))
      (make-reading :case-name case-name :bound bound :body body))))

(defun print-reading (reading)
  (format nil "        ~a(~a) -> ~a~%"
          (reading-case-name reading)
          (if (search (reading-bound reading) (part-text (reading-body reading)))
              (reading-bound reading)
              "_")
          (part-text (reading-body reading))))

(defun read-choice (maker place cases kind)
  "The rows of a when that reads some cases of a choice: its text and the readings."
  (let ((readings (loop for entry in cases
                        collect (read-case maker entry kind))))
    (values (format nil "when ~a {~%~{~a~}    }" place (mapcar #'print-reading readings))
            readings)))

(defun run-reading (readings case-name value names)
  (let ((reading (find case-name readings :key #'reading-case-name :test #'string= :from-end t)))
    (run-part (reading-body reading) (acons (reading-bound reading) value names))))

;; What a choice step is made of. A case is the name of a case and the kind it holds.
(defstruct choice-step
  name
  held
  between
  type-name
  cases
  one
  two
  first-part
  second-part
  ;; The number that picks one of a list of two, or NIL without a list.
  by
  middle-kind
  middle-rows
  middle-part
  test
  third-part
  last-rows)

(defun start-choice-step (maker)
  (let* ((name (new-name maker "choice_"))
         (held (new-name maker "n"))
         (between (new-name maker "n")))
    (destructuring-bind (type-name cases) (pick maker (declared-choices (maker-declared maker)))
      (let* ((one (pick maker cases))
             (two (pick maker cases))
             (first-part (settle-part maker (cdr one) 1))
             (second-part (settle-part maker (cdr two) 1)))
        (make-choice-step :name name :held held :between between :type-name type-name
                          :cases cases :one one :two two
                          :first-part first-part :second-part second-part)))))

(defun is-index-kind (kind)
  (and (eq (number-kind-form kind) :whole)
       (>= (number-kind-low kind) 0)))

(defun write-choice-var (maker step)
  "The var of the step, which may start as one of a list of two."
  (let* ((name (choice-step-name step))
         (type-name (choice-step-type-name step))
         (start (format nil "~a(~a)"
                        (car (choice-step-one step))
                        (part-text (choice-step-first-part step))))
         (text ""))
    (when (is-likely maker 0.4d0)
      (let ((by (make-with-type maker 1 #'is-index-kind)))
        (setf (choice-step-by step) by)
        (setf text (format nil "    all_~a: [~a; 2] = [~a, ~a(~a)]~%"
                           name
                           type-name
                           start
                           (car (choice-step-two step))
                           (part-text (choice-step-second-part step))))
        (setf start (format nil "all_~a[~a % 2]" name (part-text by)))))

    (values (format nil "~a    var ~a: ~a = ~a~%" text name type-name start) start)))

(defun write-choice-middle (maker step start)
  "What is read before a row may change the var."
  (let ((kind (any-kind maker))
        (between (choice-step-between step))
        (middle nil))
    (setf (choice-step-middle-kind step) kind)

    (if (choice-step-by step)
        (multiple-value-bind (text readings)
            (read-choice maker start (choice-step-cases step) kind)
          (setf middle text)
          (setf (choice-step-middle-rows step) readings))
        (let ((part (settle-part maker kind 2)))
          (setf (choice-step-middle-part step) part)
          (setf middle (part-text part))))

    (name-part maker between kind)

    (format nil "    ~a: ~a = ~a~%" between (number-kind-name kind) middle)))

(defun write-choice-change (maker step)
  (let ((test (make-truth maker 2))
        (third-part (settle-part maker (cdr (choice-step-two step)) 1)))
    (setf (choice-step-test step) test)
    (setf (choice-step-third-part step) third-part)

    (format nil "    when ~a {~%        true -> ~a = ~a(~a)~%        false -> none~%    }~%"
            (part-text test)
            (choice-step-name step)
            (car (choice-step-two step))
            (part-text third-part))))

(defun write-choice-end (maker step kind)
  (multiple-value-bind (text readings)
      (read-choice maker (choice-step-name step) (choice-step-cases step) kind)
    (setf (choice-step-last-rows step) readings)

    (format nil "    ~a: ~a = ~a~%    _ = ~a~%    _ = ~a~%"
            (choice-step-held step)
            (number-kind-name kind)
            text
            (choice-step-between step)
            (choice-step-held step))))

(defun pick-choice-value (step names)
  "The case and the value that the var starts with."
  (let ((case-name (car (choice-step-one step)))
        (value (run-part (choice-step-first-part step) names)))
    (when (choice-step-by step)
      (let ((other (run-part (choice-step-second-part step) names)))
        (when (oddp (run-part (choice-step-by step) names))
          (setf case-name (car (choice-step-two step)))
          (setf value other))))

    (values case-name value)))

(defun run-choice-step (step names)
  "The two values that the step leaves, each with its name."
  (multiple-value-bind (case-name value) (pick-choice-value step names)
    (let* ((middle (if (choice-step-by step)
                       (run-reading (choice-step-middle-rows step) case-name value names)
                       (run-part (choice-step-middle-part step) names)))
           (between (cons (choice-step-between step) middle))
           (inside (cons between names)))
      (when (run-part (choice-step-test step) inside)
        (setf case-name (car (choice-step-two step)))
        (setf value (run-part (choice-step-third-part step) inside)))

      (list between
            (cons (choice-step-held step)
                  (run-reading (choice-step-last-rows step) case-name value inside))))))

(defun write-choice-step (maker kind)
  "A choice, or one of a list, that a row may change, and what is read before and after."
  (let ((step (start-choice-step maker)))
    (multiple-value-bind (var-text start) (write-choice-var maker step)
      (let* ((middle-text (write-choice-middle maker step start))
             (change-text (write-choice-change maker step))
             (end-text (write-choice-end maker step kind)))
        (name-part maker (choice-step-held step) kind)

        (values (format nil "~a|~a" (choice-step-held step) (choice-step-between step))
                (concatenate 'string var-text middle-text change-text end-text)
                (lambda (names)
                  (run-choice-step step names)))))))

(defun print-maybe-start (name inner test some-part)
  (format nil "    ~a: Maybe<~a> = when ~a {~%        true -> Some(~a)~%~a    }~%"
          name
          (number-kind-name inner)
          (part-text test)
          (part-text some-part)
          (format nil "        false -> Nothing~%")))

(defun print-maybe-end (held kind name bound body other)
  (format nil "    ~a: ~a = when ~a {~%        Some(~a) -> ~a~%        Nothing -> ~a~%    }~%"
          held (number-kind-name kind) name bound (part-text body) (part-text other)))

(defun write-maybe (maker kind)
  "A Maybe that a when takes apart again: its name, text and what it gives."
  (let* ((name (new-name maker "maybe_"))
         (held (new-name maker "n"))
         (inner (any-kind maker))
         (test (make-truth maker 2))
         (some-part (settle-part maker inner 1))
         (bound (new-name maker "held_"))
         (body (make-with-name maker bound inner (lambda () (settle-part maker kind 2))))
         (other (settle-part maker kind 1))
         (text (concatenate 'string
                            (print-maybe-start name inner test some-part)
                            (print-maybe-end held kind name bound body other))))
    (name-part maker held kind)

    (values held
            text
            (lambda (names)
              (if (run-part test names)
                  (run-part body (acons bound (run-part some-part names) names))
                  (run-part other names))))))

(defun write-record-items (maker fields)
  (loop for (field . kind) in fields
        collect (cons field (settle-part maker kind 1))))

(defun print-record-start (name type-name items changes)
  (format nil "    ~:[~;var ~]~a: ~a = ~a { ~{~a~^, ~} }~%"
          changes
          name
          type-name
          type-name
          (loop for (field . part) in items
                collect (format nil "~a = ~a" field (part-text part)))))

(defun run-record-step (name items changes field test value names)
  "Each field of the record with its value."
  (let* ((made (loop for (one . part) in items
                     collect (cons (format nil "~a.~a" name one) (run-part part names))))
         (inside (append made names)))
    (if (and changes (run-part test inside))
        (cons (cons (format nil "~a.~a" name field) (run-part value inside)) made)
        made)))

(defun print-record-change (test name field value)
  (format nil "    when ~a {~%        true -> ~a.~a = ~a~%~a    }~%"
          (part-text test)
          name
          field
          (part-text value)
          (format nil "        false -> none~%")))

(defun write-record-step (maker)
  "A record, of which a row may change one field: its name, text and what it gives."
  (let ((name (new-name maker "pair_")))
    (destructuring-bind (type-name fields) (pick maker (declared-records (maker-declared maker)))
      (let* ((items (write-record-items maker fields))
             (changes (is-likely maker 0.7d0))
             (text (print-record-start name type-name items changes)))
        (loop for (field . kind) in fields
              do (name-part maker (format nil "~a.~a" name field) kind))

        (destructuring-bind (field . kind) (pick maker fields)
          (let* ((test (make-truth maker 2))
                 (value (settle-part maker kind 2)))
            (when changes
              (setf text (concatenate 'string text (print-record-change test name field value))))

            (values name
                    text
                    (lambda (names)
                      (run-record-step name items changes field test value names)))))))))
