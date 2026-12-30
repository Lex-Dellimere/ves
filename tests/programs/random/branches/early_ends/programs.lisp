;;;; Whole programs of functions that take functions and end early, some of them with waits.

(defpackage :early-ends-programs
  (:use :cl :ves-base/seeded-random :more-random :word-model :routines :early-ends-keepers
        :early-ends-tests :early-ends-bodies :early-ends-wait-conditions)
  (:import-from :loop-steps #:make-statement #:statement-lines #:list-lines #:choose-proof
                #:print-logged-call #:print-whole-program)
  (:export #:draw-program))

(in-package :early-ends-programs)

(defparameter *calls-of-each* 6)

(defstruct size
  "How many functions a program has, and the counts of statements that each may have."
  keepers
  users
  keeper-statements
  user-statements)

(defparameter *sizes*
  (list (make-size :keepers '(1) :users 1 :keeper-statements '(1 2) :user-statements '(1))
        (make-size :keepers '(1 2) :users 2 :keeper-statements '(1 2 3) :user-statements '(1 2))
        (make-size :keepers '(2 3 4) :users 3 :keeper-statements '(2 3 4 5)
                   :user-statements '(3 4 5 6))))

(defparameter *variable-types* '("u32" "u32" "u64" "u16" "u8" "i32"))

(defparameter *given-numbers* '(0 1 2 3 5 7 100 255 65535 65536 4294967295))

(defun draw-variables (source words)
  (loop for word in words
        collect (make-value :name word :type (choose source *variable-types*))))

(defun draw-functions (source)
  (let ((test (make-value :name "is_meant" :type *test-function*))
        (number (make-value :name "remake" :type *number-function*)))
    (choose-one-of source (list test) (list test) (list test number) (list number))))

(defun list-first-writes (writer)
  "One write for each variable, since the build asks for a change of every var."
  (loop for variable in (writer-variables writer)
        collect (let ((inner (copy-writer writer)))
                  (setf (writer-values inner)
                        (append (writer-values writer)
                                (remove variable (writer-variables writer))))
                  (setf (writer-variables inner) (list variable))
                  (draw-write inner))))

(defun make-call-statement (name)
  (make-statement :lines (list (format nil "_ = ~a(1)" name))
                  :work (lambda (state) (funcall (read-name state name) 1))))

(defun list-missing-calls (functions statements ending)
  "The build asks that every function is called that somebody hands in."
  (let ((lines (append (list-lines statements) (list (expression-text ending)))))
    (loop for function in functions
          for name = (value-name function)
          unless (loop for line in lines
                         thereis (search (format nil "~a(" name) line))
            collect (make-call-statement name))))

(defun draw-keeper (source counter name keepers size has-waits)
  "It may call the ones before it."
  (let* ((changes (draw-variables source (choose-one-of source '("total") '("total" "other"))))
         (items (loop for word in (choose-one-of source '("item") '("item" "more"))
                      collect (make-value :name word :type "u32")))
         (functions (draw-functions source))
         (result (choose-one-of source "bool" "bool" "bool" "u32"))
         (writer (make-writer :source source :values items :variables changes
                              :functions functions :keepers keepers :result result
                              :counter counter :has-waits has-waits)))
    (multiple-value-bind (statements ending)
        (draw-body writer (choose source (size-keeper-statements size)))
      (let ((whole-body (append statements (list-first-writes writer))))
        (make-keeper :name name :changes changes :items items :functions functions
                     :result result
                     :statements (append (list-missing-calls functions whole-body ending)
                                         whole-body)
                     :ending ending)))))

(defun list-unread-lines (names lines)
  "The build asks that every parameter is read."
  (loop for name in names
        unless (loop for line in lines
                       thereis (search name line))
          collect (format nil "_ = ~a" name)))

(defun print-parameters (values &optional (word ""))
  (loop for value in values
        collect (format nil "~a~a: ~a" word (value-name value) (value-type value))))

(defun print-function (name parameters result lines)
  (format nil "~a(~{~a~^, ~}) = ~a {~%~a~%}~%~%" name parameters result (indent-lines lines 1)))

(defun print-keeper (keeper)
  (let* ((lines (append (list-lines (keeper-statements keeper))
                        (list (expression-text (keeper-ending keeper)))))
         (item-names (mapcar #'value-name (keeper-items keeper))))
    (print-function (keeper-name keeper)
                    (append (print-parameters (keeper-changes keeper) "change ")
                            (print-parameters (keeper-items keeper))
                            (print-parameters (keeper-functions keeper)))
                    (keeper-result keeper)
                    (append (list-unread-lines item-names lines) lines))))

(defstruct home
  "What a function declares for some of its variables. Each starts with 1. Only a record has a type
of its own."
  variables
  declaration
  (type-text ""))

(defun draw-plain-home (counter type)
  (let ((name (take-variable-name counter "sum")))
    (make-home :variables (list (make-value :name name :type type))
               :declaration (format nil "var ~a: ~a = 1" name type))))

(defun draw-record-home (source counter type)
  "Two fields. The second one may have another type."
  (let* ((name (take-variable-name counter "pair"))
         (type-name (string-capitalize name))
         (other-type (choose source *variable-types*)))
    (make-home :variables (list (make-value :name (format nil "~a.one" name) :type type)
                                (make-value :name (format nil "~a.two" name) :type other-type))
               :declaration (format nil "var ~a: ~a = ~a { one = 1, two = 1 }"
                                    name type-name type-name)
               :type-text (format nil "type ~a: record {~%    one: ~a~%    two: ~a~%}~%~%"
                                  type-name type other-type))))

(defun draw-list-home (counter type)
  (let ((name (take-variable-name counter "list")))
    (make-home :variables (loop for place below 3
                                collect (make-value :name (format nil "~a[~d]" name place)
                                                    :type type))
               :declaration (format nil "var ~a: [~a; 3] = [1, 1, 1]" name type))))

(defun draw-home (source counter type)
  (ecase (draw-below source 4)
    ((0 1) (draw-plain-home counter type))
    (2 (draw-record-home source counter type))
    (3 (draw-list-home counter type))))

(defstruct user
  "A function that the reactor calls. Its variables start with 1."
  name
  items
  homes
  variables
  statements
  ending)

(defun draw-user (source counter name keepers size has-waits)
  (let* ((items (list (make-value :name "given" :type "u32") (make-value :name "wide" :type "u64")))
         (types (remove-duplicates (loop for keeper in keepers
                                         append (mapcar #'value-type (keeper-changes keeper)))
                                   :test #'string=))
         (homes (loop for type in (append types types)
                      collect (draw-home source counter type)))
         (variables (loop for home in homes
                          append (home-variables home)))
         (writer (make-writer :source source :values items :variables variables :keepers keepers
                              :result "u64" :counter counter :has-waits has-waits)))
    (multiple-value-bind (statements ending)
        (draw-body writer (choose source (size-user-statements size)))
      (make-user :name name :items items :homes homes :variables variables
                 :statements (append (list-first-writes writer) statements)
                 :ending ending))))

(defun take-variable-name (counter word)
  (take-new-name (make-writer :counter counter) word))

(defun print-user (user)
  (let ((lines (append (list-lines (user-statements user))
                       (list (expression-text (user-ending user))))))
    (format nil "~{~a~}~a"
            (mapcar #'home-type-text (user-homes user))
            (print-function (user-name user)
                            (print-parameters (user-items user))
                            "u64"
                            (append (list-unread-lines (mapcar #'value-name (user-items user))
                                                       lines)
                                    (mapcar #'home-declaration (user-homes user))
                                    lines)))))

(defun run-user (user given wide)
  (let ((state (make-hash-table :test #'equal)))
    (setf (gethash "given" state) given)
    (setf (gethash "wide" state) wide)

    (dolist (variable (user-variables user))
      (setf (gethash (value-name variable) state) 1))

    (run-body (user-statements user) (user-ending user) state)))

(defun draw-calls (source users)
  (loop for user in users
        append (loop repeat *calls-of-each*
                     collect (list user (choose source *given-numbers*)
                                   (draw-bits source 40)))))

(defun print-calls (calls)
  (cons "z = Atomic::read(zero)"
        (loop for (user given wide) in calls
              for index from 0
              append (print-logged-call index
                                        (user-name user)
                                        (format nil "z +% ~d, (z as u64) +% ~d" given wide)))))

(defun list-wanted (calls)
  (loop for (user given wide) in calls
        for index from 0
        collect (format nil "~d ~d" index (run-user user given wide))))

(defun draw-keepers (source counter size has-waits)
  "The newest stands first."
  (let ((keepers '()))
    (dotimes (index (choose source (size-keepers size)) keepers)
      (push (draw-keeper source counter (format nil "keep~d" index) keepers size has-waits)
            keepers))))

(defun draw-program (source &key has-waits)
  (let* ((proof (choose-proof source))
         (counter (make-counter))
         (size (choose source *sizes*))
         (keepers (draw-keepers source counter size has-waits))
         (users (loop for index below (size-users size)
                      collect (draw-user source counter (format nil "use~d" index) keepers
                                         size has-waits)))
         (calls (draw-calls source users))
         (functions (append (mapcar #'print-keeper (reverse keepers)) (mapcar #'print-user users)))
         (helpers (list-wait-helpers (format nil "~{~a~}" functions))))
    (make-program :text (print-whole-program (append helpers functions) (print-calls calls))
                  :wanted (list-wanted calls)
                  :proof proof)))
