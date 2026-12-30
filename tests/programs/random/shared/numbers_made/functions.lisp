;;;; The declarations that the functions use, and whole functions.

(in-package :numbers-made)

(defun print-end-kinds (low high base)
  (format nil "~a..~a" (print-end low base) (print-end high base)))

(defun add-ruled-head (maker name base ends)
  (add-head maker (format nil "type ~a: ~a ? ~a~%" name (number-kind-name base) ends)))

(defun declare-whole-rule (maker)
  (let* ((base (pick maker (if (is-likely maker 0.7d0) *whole-kinds* *scaled-kinds*)))
         (one (edge maker (number-kind-low base) (number-kind-high base)))
         (two (edge maker (number-kind-low base) (number-kind-high base)))
         (low (min one two))
         (high (max one two))
         (declared (maker-declared maker)))
    (unless (or (= low high)
                (and (= low (number-kind-low base)) (= high (number-kind-high base))))
      (let ((name (new-name maker "Rule")))
        (setf (declared-ruled declared)
              (append (declared-ruled declared) (list (make-ruled-kind name base low high))))
        (add-ruled-head maker name base (print-end-kinds low high base))))))

(defun pick-float-ends (maker base)
  (let ((low (edge-float maker base))
        (high (edge-float maker base)))
    (when (< high low)
      (rotatef low high))

    (if (or (= low high) (is-likely maker 0.5d0))
        (values-list (pick maker '((0.5d0 1000d0) (-180d0 180d0) (0d0 1d0) (-1d0 3.5d0))))
        (values low high))))

(defun declare-float-rule (maker)
  (let ((base (pick maker (list *f32* *f64*)))
        (declared (maker-declared maker)))
    (multiple-value-bind (low high) (pick-float-ends maker base)
      (let ((name (new-name maker "Rule")))
        (setf (declared-floats declared)
              (append (declared-floats declared)
                      (list (make-ruled-kind name base (+ low 0d0) (+ high 0d0)))))
        (add-ruled-head maker
                        name
                        base
                        (format nil "~a..~a"
                                (string-trim "()" (print-float low))
                                (string-trim "()" (print-float high))))))))

(defun declare-rules (maker)
  (loop repeat (draw-from maker 1 4)
        do (declare-whole-rule maker))

  (loop repeat (draw-from maker 0 2)
        do (declare-float-rule maker)))

(defun print-record-head (name fields)
  (format nil "type ~a: record {~%~{~a~}}~%"
          name
          (loop for (field . kind) in fields
                collect (format nil "    ~a: ~a~%" field (number-kind-name kind)))))

(defun declare-record (maker)
  (let* ((name (new-name maker "Pair"))
         (fields (loop repeat (pick maker '(2 3))
                       collect (let ((field (new-name maker "field")))
                                 (cons field (any-kind maker)))))
         (declared (maker-declared maker)))
    (setf (declared-records declared)
          (append (declared-records declared) (list (list name fields))))
    (setf (declared-fields declared)
          (append (declared-fields declared) (mapcar #'car fields)))
    (add-head maker (print-record-head name fields))))

(defun declare-records (maker)
  (loop repeat (draw-from maker 0 2)
        do (declare-record maker)))

(defun list-alike-kinds (maker kind)
  "The kinds of numbers of the same size, with their different ranges."
  (remove-if-not (lambda (other)
                   (= (number-kind-bits other) (number-kind-bits kind)))
                 (append (list-ruled-and-plain maker)
                         (declared-floats (maker-declared maker)))))

(defun pick-other-case (maker alike)
  (let ((kind (if (is-likely maker 0.8d0)
                  (pick maker alike)
                  (any-kind maker))))
    (cons (new-name maker "Case") kind)))

(defun declare-choice (maker)
  (let* ((name (new-name maker "Mixed"))
         (first-kind (any-kind maker))
         (alike (list-alike-kinds maker first-kind))
         (first-case (cons (new-name maker "Case") first-kind))
         (cases (cons first-case
                      (loop repeat (pick maker '(1 1 2))
                            collect (pick-other-case maker alike))))
         (declared (maker-declared maker)))
    (setf (declared-choices declared)
          (append (declared-choices declared) (list (list name cases))))
    (add-head maker (format nil "type ~a: choice -> u8 {~%~{~a~}}~%"
                            name
                            (loop for (case-name . kind) in cases
                                  collect (format nil "    ~a: ~a~%"
                                                  case-name (number-kind-name kind)))))))

(defun declare-choices (maker)
  "Choices whose cases hold numbers of one size with different ranges, among others."
  (loop repeat (draw-from maker 0 2)
        do (declare-choice maker)))

(defun print-changer (name held kind given other test one two)
  (format nil "~a(change ~a: ~a, ~a: ~a) = none {~%    when ~a {~%        true -> ~a = ~a~%~a"
          name held (number-kind-name kind) given (number-kind-name other) (part-text test)
          held (part-text one)
          (format nil "        false -> ~a = ~a~%    }~%}~%" held (part-text two))))

(defun declare-changer (maker)
  (let* ((name (new-name maker "changes_"))
         (held (new-name maker "p"))
         (given (new-name maker "p"))
         (kind (any-kind maker))
         (other (any-kind maker))
         (declared (maker-declared maker)))
    (forget-names maker 0)
    (name-part maker held kind)
    (name-part maker given other)

    (let* ((test (make-truth maker 2))
           (one (settle-part maker kind 2))
           (two (settle-part maker kind 2))
           (work (lambda (value beside)
                   (let ((names (list (cons held value) (cons given beside))))
                     (run-part (if (run-part test names) one two) names)))))
      (add-head maker (print-changer name held kind given other test one two))
      (setf (declared-changers declared)
            (append (declared-changers declared)
                    (list (make-changer :name name :kind kind :other other :work work)))))))

(defun declare-changers (maker)
  "Functions that write a number back through a change parameter."
  (loop repeat (draw-from maker 0 2)
        do (declare-changer maker))

  (forget-names maker 0)
  (setf (fill-pointer (maker-past maker)) 0))

;; A step of a function is its line, the name that it gives and what the name holds.
(defstruct body-step
  name
  line
  work)

(defun make-list-body-step (maker entry text work)
  (destructuring-bind (name item count) entry
    (setf (maker-lists maker) (append (maker-lists maker) (list entry)))

    (make-body-step :name name
                    :line (format nil "    ~a: [~a; ~d] = ~a~%"
                                  name (number-kind-name item) count text)
                    :work work)))

(defun try-list-step (maker with-lists)
  (when (and with-lists (is-likely maker 0.6d0))
    (multiple-value-bind (entry text work) (write-list-step maker)
      (when entry
        (make-list-body-step maker entry text work)))))

(defun make-written-step (writer)
  "A step from a writer that gives a name, its whole text and what it holds."
  (multiple-value-bind (name text work) (funcall writer)
    (make-body-step :name name :line text :work work)))

(defun write-named-step (maker kind)
  "A step that writes its own declaration, or NIL."
  (let ((declared (maker-declared maker)))
    (cond
      ((is-likely maker 0.2d0)
       (make-written-step (lambda () (write-changed maker kind))))
      ((and (declared-changers declared) (is-likely maker 0.15d0))
       (make-written-step (lambda () (write-changed-by-call maker))))
      ((and (declared-choices declared) (is-likely maker 0.2d0))
       (make-written-step (lambda () (write-choice-step maker kind))))
      ((is-likely maker 0.12d0)
       (make-written-step (lambda () (write-maybe maker kind)))))))

(defun write-value-step (maker kind)
  "A value of the kind with a name, from a when, a loop, a reduce or an expression."
  (let* ((roll (draw-roll maker))
         (made (cond
                 ((< roll 0.35d0) (write-rows maker kind 2))
                 ((< roll 0.5d0) (write-loop maker kind 2))
                 ((< roll 0.6d0) (write-reduced maker kind))))
         (part (or made (settle-part maker kind (draw-from maker 1 3))))
         (name (new-name maker "n")))
    (name-part maker name kind (part-low part) (part-high part))

    (make-body-step :name name
                    :line (format nil "    ~a: ~a = ~a~%"
                                  name (number-kind-name kind) (part-text part))
                    :work (part-work part))))

(defun write-step (maker with-lists)
  (or (try-list-step maker with-lists)
      (when (and (declared-records (maker-declared maker)) (is-likely maker 0.2d0))
        (make-written-step (lambda () (write-record-step maker))))
      (let ((kind (any-kind maker)))
        (or (write-named-step maker kind)
            (write-value-step maker kind)))))

(defun is-word-at (word text place)
  "Whether the word stands at the place with no letter or number beside it."
  (flet ((is-letter-at (index)
           (and (< -1 index (length text))
                (let ((letter (char text index)))
                  (or (alphanumericp letter) (char= letter #\_))))))
    (and (not (is-letter-at (1- place)))
         (not (is-letter-at (+ place (length word)))))))

(defun has-word (word text)
  (loop for place = (search word text) then (search word text :start2 (1+ place))
        while place
          thereis (is-word-at word text place)))

(defun is-read (name words)
  "Whether one of the names of a step, joined by |, stands in the words."
  (let ((bar (position #\| name)))
    (if bar
        (or (has-word (subseq name 0 bar) words)
            (has-word (subseq name (1+ bar)) words))
        (has-word name words))))

(defun keep-read-steps (steps last-text)
  "The steps that the last value needs, in their order."
  (let ((kept '())
        (words last-text))
    (dolist (step (reverse steps) kept)
      (when (is-read (body-step-name step) words)
        (push step kept)
        (setf words (concatenate 'string words (body-step-line step)))))))

(defun run-body (parameters kept last-part values)
  (let ((names (mapcar #'cons parameters values)))
    (dolist (step kept)
      (let ((value (funcall (body-step-work step) names)))
        (if (consp value)
            (setf names (append value names))
            (setf names (acons (body-step-name step) value names)))))

    (run-part last-part names)))

(defun write-parameters (maker)
  (let ((parameters (loop repeat (pick maker '(1 2 2 3))
                          collect (let ((name (new-name maker "p")))
                                    (cons name (any-kind maker))))))
    (loop for (name . kind) in parameters
          do (name-part maker name kind))

    parameters))

(defun write-steps (maker)
  (let ((with-lists (is-likely maker 0.4d0)))
    (loop repeat (+ (draw-from maker 0 5) (if with-lists 2 0))
          collect (write-step maker with-lists))))

(defun print-function (name parameters result kept last-part)
  (format nil "~a(~{~a~^, ~}) = ~a {~%~{~a~}    ~a~%}~%"
          name
          (loop for (parameter . kind) in parameters
                collect (format nil "~a: ~a" parameter (number-kind-name kind)))
          (number-kind-name result)
          (mapcar #'body-step-line kept)
          (part-text last-part)))

(defun finish-function (maker name parameters result kept last-part)
  (let* ((names (mapcar #'car parameters))
         (made (make-made-function
                :name name
                :takes (mapcar #'cdr parameters)
                :gives result
                :text (print-function name parameters result kept last-part)
                :work (lambda (values)
                        (run-body names kept last-part values))))
         (declared (maker-declared maker)))
    (setf (declared-made declared) (append (declared-made declared) (list made)))

    made))

(defun write-function (maker name)
  "A function of this name, which later ones may call."
  (let ((outer (maker-names maker)))
    (setf (maker-names maker) (make-growing))
    (setf (maker-lists maker) '())
    (setf (fill-pointer (maker-past maker)) 0)

    (let* ((parameters (write-parameters maker))
           (steps (write-steps maker))
           (result (any-kind maker))
           (last-part (settle-part maker result 3)))
      (setf (maker-names maker) outer)

      (finish-function maker
                       name
                       parameters
                       result
                       (keep-read-steps steps (part-text last-part))
                       last-part))))
