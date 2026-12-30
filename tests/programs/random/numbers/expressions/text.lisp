;;;; Writes the nodes of a random program as Ves text.

(defpackage :expressions-text
  (:use :cl :expressions-types :expressions-nodes)
  (:import-from :ves-base/texts #:starts-with #:split-text)
  (:export #:node-text #:print-draft #:print-marked-draft))

(in-package :expressions-text)

(defparameter *generics* "larger_of(one: T, two: T) = T {
    when one > two {
        true -> one
        false -> two
    }
}

largest_of(one: T, two: T, three: T) = T -> larger_of(larger_of(one, two), three)

chosen_of(is_first: bool, one: T, two: T) = T {
    when is_first {
        true -> one
        false -> two
    }
}

exchange_of(change one: T, change two: T) = none {
    held = one
    one = two
    two = held
}

last_of(list: [T; ..64], other: T) = T {
    when length(list) {
        0 -> other
        count -> list[count - 1]
    }
}

")

;; A name that is bound and never read gets a line that reads it. Unread holds those names.
(defun write-reads (node unread stream)
  (when unread
    (dolist (name (node-binds node))
      (when (gethash name unread)
        (format stream "_ = ~a~%" name)))))

(defun write-part (part unread stream)
  (if (stringp part)
      (write-string part stream)
      (write-node part unread stream)))

(defun write-parts (node unread stream)
  (let ((parts (node-parts node)))
    (when (node-binds-first node)
      (write-part (first parts) unread stream)
      (write-reads node unread stream)
      (setf parts (rest parts)))

    (dolist (part parts)
      (write-part part unread stream))

    (unless (node-binds-first node)
      (write-reads node unread stream))))

;; While bound to a list of nodes, each line and item stands between marks that name it.
(defvar *marked* nil)

(defun write-marked (node unread stream)
  (let ((index (vector-push-extend node *marked*)))
    (format stream "~c~d~c" (code-char 1) index (code-char 2))
    (write-parts node unread stream)
    (write-char (code-char 3) stream)))

(defun write-node (node unread stream)
  (cond
    ((node-is-dropped node) nil)
    ((node-other node) (write-node (node-other node) unread stream))
    ((and *marked* (member (node-role node) '(:line :item))) (write-marked node unread stream))
    (t (write-parts node unread stream))))

(defun node-text (node unread)
  (with-output-to-string (stream)
    (write-node node unread stream)))

(defun nodes-text (nodes unread)
  (with-output-to-string (stream)
    (map nil
         (lambda (node)
           (write-node node unread stream))
         nodes)))

(defun print-state-lines (second-reactor unread)
  (format nil "~{~a~}"
          (loop for (name kind first-value) in (second-reactor-states second-reactor)
                collect (format nil "    var ~a: ~a = ~a~%"
                                name (kind-name kind) (node-text first-value unread)))))

(defun print-second-reactor (draft unread)
  (let* ((second-reactor (draft-second-reactor draft))
         (message (kind-name (messages-kind (draft-messages draft))))
         (bound (second-reactor-bound second-reactor)))
    (with-output-to-string (stream)
      (format stream "~%reactor Second {~%    owns out: Stdout = stderr~%")
      (format stream "    var rounds: u32 = 0~%~a" (print-state-lines second-reactor unread))
      (format stream "    input messages: ~a~%    input done: bool~%~%" message)
      (format stream "    on start {~%        rounds = rounds +% 1~%    }~%~%")
      (format stream "    on input messages(~a) {~%~a_ = ~a~%    }~%~%"
              bound (nodes-text (second-reactor-lines second-reactor) unread) bound)
      (format stream "    on input done(_) {~%        Show::unsigned(out, rounds)~%")
      (format stream "        Linux::exit(0)~%    }~%}~%~%")
      (format stream "connect Main.messages -> Second.messages~%")
      (format stream "connect Main.done -> Second.done~%"))))

(defun print-ending (draft unread)
  "The last lines of the first reactor: the sends to the second one, or the exit."
  (if (draft-second-reactor draft)
      (let ((messages (draft-messages draft)))
        (format nil "for ~a in 0..~d {~%send(messages, ~a)~%_ = ~a~%}~%send(done, true)~%"
                (messages-name messages)
                (messages-count messages)
                (node-text (messages-source messages) unread)
                (messages-name messages)))
      (format nil "Linux::exit(0)~%")))

(defun print-ports (draft)
  (if (draft-second-reactor draft)
      (format nil "    output messages: ~a~%    output done: bool~%"
              (kind-name (messages-kind (draft-messages draft))))
      ""))

(defun print-first-reactor (draft body ending)
  (with-output-to-string (stream)
    (format stream "reactor Main {~%    owns out: Stdout = stdout~%")
    (format stream "    owns given: Arguments = arguments~%~a~%" (print-ports draft))
    (format stream "    on start {~%~a~a~a    }~%}~%" (draft-start draft) body ending)))

(defun print-program (draft unread)
  (let* ((items (nodes-text (draft-items draft) unread))
         (body (nodes-text (draft-body draft) unread))
         (ending (print-ending draft unread))
         (second-text (if (draft-second-reactor draft)
                          (print-second-reactor draft unread)
                          ""))
         (is-generic (search "_of(" (concatenate 'string items body ending second-text))))
    (concatenate 'string
                 (if is-generic *generics* "")
                 items
                 (print-first-reactor draft body ending)
                 second-text)))

(defun is-word-letter (letter)
  (or (alphanumericp letter)
      (char= letter #\_)))

(defun count-words (text)
  (let ((counts (make-hash-table :test #'equal)))
    (loop with end = (length text)
          for start = (position-if #'is-word-letter text)
            then (position-if #'is-word-letter text :start after)
          while start
          for after = (or (position-if-not #'is-word-letter text :start start) end)
          do (incf (gethash (subseq text start after) counts 0)))

    counts))

(defun is-word-at (text place)
  (and (< place (length text))
       (is-word-letter (char text place))))

(defun find-word-start (line)
  "The place behind var or an opening bracket at the start of the line."
  (cond
    ((and (starts-with "var " line) (is-word-at line 4)) 4)
    ((and (is-word-at line 1) (find (char line 0) "([")) 1)
    (t 0)))

(defun find-defined-word (line)
  "The word that a line defines: its first one, if the first = in the line is an assignment."
  (let ((mark (position #\= line)))
    (when (and mark
               (plusp mark)
               (not (find (char line (1- mark)) "=!<>"))
               (not (and (< (1+ mark) (length line)) (char= (char line (1+ mark)) #\=))))
      (let ((start (find-word-start line)))
        (when (and (< start mark) (is-word-at line start))
          (subseq line start (position-if-not #'is-word-letter line :start start)))))))

(defun find-unread (draft plain)
  "The names that a node binds and that stand in the text only where they are bound."
  (let ((counts (count-words plain))
        (unread (make-hash-table :test #'equal)))
    (dolist (line (split-text plain (string #\Newline)))
      (let ((word (find-defined-word line)))
        (when word
          (decf (gethash word counts 0)))))

    (dolist (node (list-every-node draft))
      (dolist (name (node-binds node))
        (when (<= (gethash name counts 0) 1)
          (setf (gethash name unread) t))))

    unread))

(defun print-draft (draft)
  "The text of the program, and the names that it reads on lines of their own."
  (let ((unread (find-unread draft (print-program draft nil))))
    (values (print-program draft unread) unread)))

(defun print-marked-draft (draft unread)
  "The text with a mark around each line and item, and the nodes that the marks name."
  (let ((*marked* (make-growing)))
    (values (print-program draft unread) *marked*)))
