;;;; Takes out what the compiler refused, one claim or more at a time, until a program builds.

(defpackage :proofs-settling
  (:use :cl :ves-base :expressions-types :expressions-nodes :proofs)
  (:import-from :expressions-writer #:write-literal #:list-parts #:writer-declared
                #:declared-functions)
  (:import-from :expressions-text #:node-text)
  (:import-from :argument-runs #:build-program)
  (:import-from :proofs-claims #:hunt-helpers #:hunt-late-helpers)
  (:export #:settle))

(in-package :proofs-settling)

(defparameter *rounds* 60)

(defun write-simple-fields (kind nodes)
  (append (list (format nil "~a { " (kind-name kind)))
          (loop for (name) in (kind-fields kind)
                for node in nodes
                for index from 0
                when (plusp index)
                  collect ", "
                collect (format nil "~a = " name)
                collect node)
          (list " }")))

(defun list-inner-kinds (kind)
  (case (kind-form kind)
    (:tuple (kind-items kind))
    (:array (loop repeat (kind-count kind)
                  collect (kind-item kind)))
    (t (mapcar #'cdr (kind-fields kind)))))

(defun write-simple-sequence (writer kind)
  (let* ((nodes (loop for inner in (list-inner-kinds kind)
                      collect (write-simple writer inner)))
         (parts (case (kind-form kind)
                  (:record (write-simple-fields kind nodes))
                  (:tuple (list-parts "(" nodes ")"))
                  (t (list-parts "[" nodes "]")))))
    (make-node parts 'expressions-model:work-list (list nodes) :kind kind)))

(defun write-simple-case (writer kind)
  "The first case that holds nothing, else the first case."
  (destructuring-bind (case-name . held)
      (or (find-if-not #'cdr (kind-cases kind))
          (first (kind-cases kind)))
    (if (not held)
        (make-node (list case-name)
                   'expressions-model:work-case
                   (list case-name nil)
                   :kind kind)
        (let ((node (write-simple writer held)))
          (make-node (list (format nil "~a(" case-name) node ")")
                     'expressions-model:work-case
                     (list case-name node)
                     :kind kind)))))

(defun write-simple (writer kind)
  "The plainest value of a kind."
  (case (kind-form kind)
    (:number (write-literal writer (min (max 0 (kind-low kind)) (kind-high kind))))
    (:bool (make-node (list "false")
                      'expressions-model:work-constant
                      (list nil)
                      :kind *bool-kind*))
    ((:tuple :array :record) (write-simple-sequence writer kind))
    (:bounded (make-node (list "Bounded()") 'expressions-model:work-empty '() :kind kind))
    (t (write-simple-case writer kind))))

(defun list-kept-promises (node)
  (remove-if-not (lambda (part)
                   (and (node-p part)
                        (eq (node-operation part) 'proofs-model:work-promise)
                        (not (node-is-dropped part))))
                 (node-parts node)))

(defun simplify-function (program node)
  "Makes the last value of the function of the item plain. True unless it was plain already."
  (let* ((writer (proof-program-writer program))
         (held (find-if (lambda (held)
                          (member (routine-body held) (node-parts node)))
                        (declared-functions (writer-declared writer)))))
    (when (and held
               (routine-result held)
               (not (member held (proof-program-simplified program))))
      (push held (proof-program-simplified program))

      (let* ((parts (node-parts (routine-body held)))
             (last-node (nth (- (length parts) 3) parts)))
        (setf (node-other last-node) (write-simple writer (routine-result held))))

      t)))

(defun take-out-of-item (program node code)
  (let ((promises (list-kept-promises node)))
    (cond
      ((and promises (member code '("V0411" "V0416" "V0417" "V0418") :test #'string=))
       (setf (node-is-dropped (first promises)) t))
      ((simplify-function program node))
      (promises (setf (node-is-dropped (first promises)) t))
      (t (setf (node-is-dropped node) t)))))

(defun take-out (program node code)
  "Takes out what the compiler refused."
  (if (eq (node-role node) :line)
      (setf (node-is-dropped node) t)
      (take-out-of-item program node code)))

(defun is-word-letter (letter)
  (or (alphanumericp letter)
      (char= letter #\_)))

(defun find-head (line)
  "The name of a function or call that starts the line, or NIL."
  (let ((end (position-if-not #'is-word-letter line)))
    (when (and end (plusp end) (char= (char line end) #\())
      (subseq line 0 end))))

(defun drop-users (program head)
  "Drops every line that calls the helper, and the helper itself when no line does."
  (let* ((hunt (proof-program-hunt program))
         (is-first (assoc head (hunt-helpers hunt) :test #'string=))
         (call (format nil "~a(" head))
         (users (remove-if-not (lambda (node)
                                 (and (eq (node-role node) :line)
                                      (contains call
                                                (node-text node (proof-program-unread program)))))
                               (list-every-node (proof-program-draft program)))))
    (dolist (node users)
      (setf (node-is-dropped node) t))

    (unless users
      (if is-first
          (setf (hunt-helpers hunt)
                (remove head (hunt-helpers hunt) :key #'car :test #'string=))
          (setf (hunt-late-helpers hunt)
                (remove head (hunt-late-helpers hunt) :key #'car :test #'string=))))

    t))

(defun take-out-users (program text line)
  "An error outside every statement lies in a helper or in what the two reactors send."
  (let* ((hunt (proof-program-hunt program))
         (heads (loop for one in (split-lines text)
                      repeat line
                      when (find-head one)
                        collect (find-head one)))
         (head (first (last heads)))
         (draft (proof-program-draft program)))
    (cond
      ((and head
            (or (assoc head (hunt-helpers hunt) :test #'string=)
                (assoc head (hunt-late-helpers hunt) :test #'string=)))
       (drop-users program head))
      ((draft-second-reactor draft)
       (setf (draft-second-reactor draft) nil)
       t))))

(defun find-main-line (place)
  (let ((start (length "src/main.ves:")))
    (when (and place (starts-with "src/main.ves:" place))
      (let ((digits (subseq place start)))
        (when (and (plusp (length digits)) (every #'digit-char-p digits))
          (parse-integer digits))))))

(defun list-placed-errors (message)
  "The code and the line of each error that names a line of the main file."
  (loop for found in (read-messages message)
        for line = (find-main-line (message-place found))
        when (and line (string= (message-kind found) "error"))
          collect (cons (message-code found) line)))

(defun take-out-refused (program text holders errors)
  "Takes out what the errors name. True if something went."
  (let ((changed nil))
    (loop for (code . line) in errors
          for node = (gethash line holders)
          do (cond
               ((not node)
                (when (take-out-users program text line)
                  (setf changed t)))
               ((not (node-is-dropped node))
                (take-out program node code)
                (setf changed t))))

    changed))

(defun settle (program folder compiler)
  "Compiles again and again, each time without what was refused. NIL once the program builds."
  (let ((message nil))
    (loop repeat *rounds*
          do (multiple-value-bind (text holders) (write-marked-text program)
               (setf message (build-program compiler folder text))
               (unless message
                 (return-from settle nil))

               (let ((errors (list-placed-errors message)))
                 (unless (and errors (take-out-refused program text holders errors))
                   (return-from settle message)))))

    (format nil "still refused after ~d rounds: ~a" *rounds* message)))
