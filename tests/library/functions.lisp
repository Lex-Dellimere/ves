;;;; The functions of the library, and which of them change a device or memory.

(in-package :closed-names)

(defparameter *stores*
  "\\bNative::(store|clear|run|start_program|restart|atomic|semihost)\\w*")

(defparameter *module* "(?ms)^module ([\\w:]+) \\{\\n(.*?)^\\}")

(defparameter *function*
  (concatenate
   'string
   "(?ms)^    (\\w+)\\(((?:[^()]|\\((?:[^()]|\\([^()]*\\))*\\))*)\\) = [^\\n{]*?"
   "(?:\\{\\n(.*?)^    \\}|-> ([^\\n]*?))(?: \\$ \\{\\n(.*?)^    \\})?$"))

(defstruct ves-function
  folder
  module
  name
  parameters
  body
  is-public)

(defun read-functions-of (folder module text)
  (loop for (nil name parameters body line claims) in (find-matches *function* text)
        collect (make-ves-function
                 :folder folder
                 :module module
                 :name name
                 :parameters (join-texts (split-words parameters) " ")
                 :body (or body line "")
                 :is-public (and (member "public" (split-words (or claims "")) :test #'string=)
                                 t))))

(defun read-functions (folder text)
  (loop for (nil module body) in (find-matches *module* text)
        append (read-functions-of folder module body)))

(defun name-function (ves-function)
  (format nil "~A::~A" (ves-function-module ves-function) (ves-function-name ves-function)))

(defun find-last-part (module)
  (first (last (split-text module "::"))))

(defun is-model (ves-function)
  "The flash of the model lies in the process itself, and its tests change it on purpose."
  (and (string= (ves-function-folder ves-function) "targets/Linux")
       (string= (ves-function-module ves-function) "Flash")))

(defun calls-one-of (ves-function names)
  "Names is a table of the last part of a module and a name."
  (let ((own (find-last-part (ves-function-module ves-function))))
    (some (lambda (call)
            (destructuring-bind (whole module name) call
              (declare (ignore whole))

              (gethash (format nil "~A::~A" (or module own) name) names)))
          (find-matches "(?:(\\w+)::)?\\b([a-z]\\w*)\\(" (ves-function-body ves-function)))))

(defun find-changing (functions)
  "The functions that store by address, by themselves or through others."
  (let ((rest (remove-if #'is-model functions))
        (names (make-hash-table :test 'equal))
        (changing nil))
    (loop for found = (remove-if-not (lambda (one)
                                       (if changing
                                           (calls-one-of one names)
                                           (find-match *stores* (ves-function-body one))))
                                     rest)
          while found
          do (dolist (one found)
               (setf (gethash (format nil "~A::~A"
                                      (find-last-part (ves-function-module one))
                                      (ves-function-name one))
                              names)
                     t))

             (setf changing (append changing found))
             (setf rest (remove-if (lambda (one) (member one found)) rest)))

    changing))
