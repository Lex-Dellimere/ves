;;;; An editor that speaks the Language Server Protocol with one ves serve.

(defpackage :editor
  (:use :cl :ves-base :ves-base/json :checks :text-places)
  (:export #:editor #:with-editor #:editor-id #:editor-program
           #:editor-notices #:editor-texts #:editor-versions #:editor-answers
           #:editor-abilities
           #:make-frame #:send-bytes #:send-message #:notify #:ask-later #:hold-messages
           #:release-messages #:read-message #:take-message #:take-waiting #:gather-messages
           #:take-answer #:take-result #:request
           #:make-uri #:cut-uri #:make-file-item #:make-spot #:add-fields
           #:start-session #:open-text #:change-text #:set-text #:read-text-of #:settle
           #:is-note #:list-notes #:close-editor))

(in-package :editor)

(defconstant +longest-life+ 600)
(defparameter *head-end* #(13 10 13 10))

(defstruct editor
  "Pending holds bytes of a message that is not whole yet, and held the frames that wait for
release-messages. Notices and answers have come and were not asked for yet."
  program
  (pending (encode-text ""))
  (held '())
  is-holding
  (request-count 0)
  (notices '())
  (answers (make-hash-table :test 'equal))
  abilities
  (texts (make-hash-table :test 'equal))
  (versions (make-hash-table :test 'equal))
  is-closed)

(defun editor-id (editor)
  "The number of the service's process."
  (program-id (editor-program editor)))

;;; Messages to the service

(defun make-frame (body)
  "The bytes of a message. The body is a text or bytes."
  (let ((bytes (if (stringp body)
                   (encode-text body)
                   body)))
    (concatenate '(vector (unsigned-byte 8))
                 (encode-text (format nil "Content-Length: ~D~C~C~C~C"
                                      (length bytes) #\Return #\Newline #\Return #\Newline))
                 bytes)))

(defun send-bytes (editor bytes)
  (send-input (editor-program editor) bytes))

(defun send-message (editor message)
  (let ((frame (make-frame (print-json message))))
    (if (editor-is-holding editor)
        (push frame (editor-held editor))
        (send-bytes editor frame))))

(defun hold-messages (editor)
  "Messages wait until release-messages sends them in one write."
  (setf (editor-is-holding editor) t))

(defun release-messages (editor)
  (let ((frames (reverse (editor-held editor))))
    (setf (editor-held editor) '())
    (setf (editor-is-holding editor) nil)
    (send-bytes editor (apply #'concatenate '(vector (unsigned-byte 8)) frames))))

(defun notify (editor method params)
  (send-message editor (make-json-object "jsonrpc" "2.0" "method" method "params" params)))

(defun ask-later (editor method params)
  "Sends a request and gives its number."
  (let ((number (incf (editor-request-count editor))))
    (send-message editor
                  (make-json-object "jsonrpc" "2.0" "id" number "method" method "params" params))

    number))

;;; Messages from the service

(defun read-size (head)
  (let* ((line (decode-text head))
         (start (1+ (position #\: line))))
    (parse-integer line :start start :junk-allowed t)))

(defun take-whole-message (editor)
  "The next message when all of it has come, or NIL."
  (let* ((pending (editor-pending editor))
         (head-end (search *head-end* pending)))
    (when head-end
      (let* ((start (+ head-end (length *head-end*)))
             (end (+ start (read-size (subseq pending 0 head-end)))))
        (when (>= (length pending) end)
          (setf (editor-pending editor) (subseq pending end))
          (parse-json (subseq pending start end)))))))

(defun take-bytes (editor seconds)
  "Reads what comes within the seconds. Gives how many bytes came."
  (let ((bytes (read-output-piece (editor-program editor) :seconds seconds)))
    (unless bytes
      (error "the service has ended"))

    (setf (editor-pending editor)
          (concatenate '(vector (unsigned-byte 8)) (editor-pending editor) bytes))

    (length bytes)))

(defun read-seconds ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defun read-message (editor &key (seconds 20))
  "The next message, or NIL when none comes within the seconds."
  (loop with end = (+ (read-seconds) seconds)
        for message = (take-whole-message editor)
        when message
          return message
        when (>= (read-seconds) end)
          return nil
        do (take-bytes editor (max 0 (- end (read-seconds))))))

(defun is-answer (message)
  (and (nth-value 1 (find-json message "id"))
       (not (find-json message "method"))))

(defun keep-message (editor message)
  (if (is-answer message)
      (setf (gethash (read-field message "id") (editor-answers editor)) message)
      (setf (editor-notices editor) (append (editor-notices editor) (list message)))))

(defun take-message (editor &key (seconds 20))
  "Keeps the next message. It is a fault when none comes."
  (keep-message editor
                (or (read-message editor :seconds seconds)
                    (error "no message from the service in ~A seconds" seconds))))

(defun take-waiting (editor)
  "Keeps all messages that are there, without a wait."
  (loop while (plusp (take-bytes editor 0)))

  (loop for message = (take-whole-message editor)
        while message
        do (keep-message editor message)))

(defun gather-messages (editor seconds)
  "Keeps what comes within the seconds. Gives the numbers of all answers that nobody took yet."
  (loop with end = (+ (read-seconds) seconds)
        for message = (read-message editor :seconds (max 0 (- end (read-seconds))))
        while message
        do (keep-message editor message))

  (loop for number being the hash-keys of (editor-answers editor)
        collect number))

(defun take-answer (editor number &key (seconds 20))
  "The whole message that answers."
  (let ((answers (editor-answers editor)))
    (loop until (gethash number answers)
          do (take-message editor :seconds seconds))

    (prog1 (gethash number answers)
      (remhash number answers))))

(defun read-result (message)
  "The result, NIL for null, or the error with its code and its words."
  (multiple-value-bind (refusal is-refused) (find-json message "error")
    (if is-refused
        refusal
        (let ((result (read-field message "result")))
          (if (eq result 'null)
              nil
              result)))))

(defun take-result (editor number &key (seconds 20))
  (read-result (take-answer editor number :seconds seconds)))

(defun request (editor method params &key (seconds 20))
  (take-result editor (ask-later editor method params) :seconds seconds))

(defun is-note (message method)
  (equal (find-json message "method") method))

(defun list-notes (notices method)
  "The parameters of all notices with this method."
  (loop for notice in notices
        when (is-note notice method)
          collect (find-json notice "params")))

;;; Files

(defun make-uri (path)
  (format nil "file://~A" path))

(defun cut-uri (uri)
  "The path in such an address."
  (subseq uri (length "file://")))

(defun make-file-item (path)
  "What a request on a whole file gives."
  (make-json-object "textDocument" (make-json-object "uri" (make-uri path))))

(defun add-fields (object &rest names-and-values)
  "A copy of the object with more fields."
  (let ((copy (make-json-object)))
    (maphash (lambda (name value)
               (setf (gethash name copy) value))
             object)

    (loop for (name value) on names-and-values by #'cddr
          do (setf (gethash name copy) value))

    copy))

(defun make-spot (path line column)
  "The parameters of a request at one place of a file."
  (add-fields (make-file-item path) "position" (make-position line column)))

(defun read-text-of (editor path)
  "The text that the editor shows."
  (or (gethash path (editor-texts editor))
      (error "~A is not open" path)))

(defun open-text (editor path &optional (text (read-text path)))
  (setf (gethash path (editor-versions editor)) 1)
  (setf (gethash path (editor-texts editor)) text)
  (notify editor
          "textDocument/didOpen"
          (make-json-object "textDocument" (make-json-object "uri" (make-uri path)
                                                             "languageId" "ves"
                                                             "version" 1
                                                             "text" text)))

  text)

(defun change-text (editor path text &rest changes)
  "Tells the service of changes that lead to this text."
  (setf (gethash path (editor-texts editor)) text)
  (notify editor
          "textDocument/didChange"
          (make-json-object "textDocument"
                            (make-json-object "uri" (make-uri path)
                                              "version" (incf (gethash path
                                                                       (editor-versions editor))))
                            "contentChanges"
                            (coerce changes 'vector))))

(defun set-text (editor path text)
  (change-text editor path text (make-json-object "text" text)))

(defun settle (editor path)
  "Waits for the answer to a request that waits for the check of the newest text. Gives the notices
that came, and forgets them."
  (request editor "textDocument/documentSymbol" (make-file-item path) :seconds 60)

  (prog1 (editor-notices editor)
    (setf (editor-notices editor) '())))

;;; Start and end

(defparameter *usual-abilities*
  (parse-json "{\"textDocument\": {\"publishDiagnostics\": {\"relatedInformation\": true}}}"))

(defun make-hello (folder abilities tips)
  (let ((hello (make-json-object "processId" 'null
                                 "rootUri" (if folder (make-uri folder) 'null)
                                 "capabilities" abilities)))
    (if (eq tips :unsaid)
        hello
        (add-fields hello "initializationOptions" (make-json-object "tips" tips)))))

(defun start-session (editor folder &key (abilities *usual-abilities*) tips)
  "Says hello for a folder, or for none. Gives what the service can do. With tips :unsaid nobody
says whether tips are wanted."
  (let ((result (request editor "initialize" (make-hello folder abilities tips))))
    (notify editor "initialized" (make-json-object))

    (setf (editor-abilities editor) (read-field result "capabilities"))))

(defun close-editor (editor)
  "Ends the service as an editor does, on which it has to end with 0. A second call does nothing."
  (unless (editor-is-closed editor)
    (setf (editor-is-closed editor) t)
    (request editor "shutdown" 'null)
    (notify editor "exit" 'null)
    (check-same "the exit code of the service"
                (outcome-code (finish-program (editor-program editor)))
                0)))

(defun call-with-editor (function &key front (ends-well t))
  (with-program (program (append front (list (find-compiler) "serve")) :seconds +longest-life+)
    (let ((editor (make-editor :program program)))
      (multiple-value-prog1 (funcall function editor)
        (when ends-well
          (close-editor editor))))))

(defmacro with-editor ((editor &rest options) &body body)
  "Binds an editor whose service has to end well after the body. The words of the option front stand
before the command, and with ends-well NIL the service is killed."
  `(call-with-editor (lambda (,editor) ,@body) ,@options))
