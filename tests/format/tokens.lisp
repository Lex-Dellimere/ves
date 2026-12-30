;;;; The tokens of a Ves text, and where its brackets pair up.

(in-package :run-format)

(defparameter *token*
  (concatenate
   'string
   "\"\"\"[\\s\\S]*?\"\"\"|\"(?:\\\\.|[^\"\\\\\\n])*\"|\\n|[ \\t\\r]+|[A-Za-z_][A-Za-z0-9_]*"
   "|0x[0-9A-Fa-f_]+|[0-9][0-9_]*(?:\\.[0-9][0-9_]*)?(?:e-?[0-9]+|[A-Za-z]*)"
   "|::|->|\\.\\.|[-+*][%|]|<<|>>|[=!<>]=|."))

(defparameter *token-scanner* (cl-ppcre:create-scanner *token*))

(defstruct token
  text
  spaced
  blank
  partner)

(defun split-into-pieces (text)
  (cl-ppcre:all-matches-as-strings *token-scanner* text))

(defun is-space-piece (piece)
  (every (lambda (character) (find character '(#\Space #\Tab #\Return))) piece))

(defun list-token-texts (text)
  "The pieces of the text without the runs of spaces."
  (remove-if #'is-space-piece (split-into-pieces text)))

(defun is-among (text &rest others)
  (and (member text others :test #'string=) t))

(defun read-tokens (text)
  "A vector of tokens, with line ends joined and each space noted on the token behind it."
  (let ((found (make-array 64 :adjustable t :fill-pointer 0))
        (spaced nil))
    (dolist (piece (split-into-pieces text))
      (cond ((is-space-piece piece)
             (setf spaced t))
            ((string/= piece (string #\Newline))
             (vector-push-extend (make-token :text piece :spaced spaced) found)
             (setf spaced nil))
            (t
             (cond ((zerop (length found)))
                   ((string= (token-text (aref found (1- (length found)))) piece)
                    (setf (token-blank (aref found (1- (length found)))) t))
                   (t
                    (vector-push-extend (make-token :text piece) found)))
             (setf spaced nil))))

    found))

(defun pair-brackets (found)
  (let ((opened nil))
    (loop for token across found
          for number from 0
          do (cond ((is-among (token-text token) "(" "[" "{")
                    (push number opened))
                   ((and (is-among (token-text token) ")" "]" "}") opened)
                    (let ((first-number (pop opened)))
                      (setf (token-partner (aref found first-number)) number)
                      (setf (token-partner token) first-number)))))))
